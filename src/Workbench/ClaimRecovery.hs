{-# LANGUAGE OverloadedStrings #-}

-- | Claim recovery: one occurrence loss run through the whole programme.
--
-- Insurance view: this is the "what does the programme pay, and who pays it"
-- calculation. A loss goes down a fixed waterfall:
--
-- 1. __Gross loss__: the damage at each affected location, by unit
--    (Building, BPP, Time Element).
-- 2. __Deductible__: the peril's deductible (flat, or a percentage per unit
--    per location with its minimum and maximum) is borne by the insured.
--    What is left is the __net loss after deductible__.
-- 3. __Sublimit and programme limit__: the net loss is capped at the peril's
--    sublimit (per occurrence, or what remains of the annual aggregate) and at
--    the programme limit. The part cut off is the __sublimit capped
--    reduction__. What is left is the __total insured recovery__. An annual
--    aggregate is eroded by that recovery.
-- 4. __Tower__: the recovery is walked up the tower from the ground. Each layer
--    pays what falls between its attachment and its top, up to its limit,
--    times its slice share (100% unless the broker set less). Anything the
--    layers do not pay (above the top of the tower, in a gap between layers,
--    or the part of a slice no layer covers) is the __uninsured excess__ and
--    stays with the insured.
-- 5. __Markets__: each layer's recovery is shared between the carriers on it,
--    pro rata to their signed share, to the cent. Any odd cent goes to the
--    largest signed line (the earliest on a tie). Liability is several: each
--    carrier pays its signed share of the layer loss, so a layer signed to
--    60% leaves 40% of the layer loss unplaced, and that stays with the
--    insured as the __unplaced layer retention__.
--
-- Every dollar of the gross loss is accounted for:
--
-- > gross loss = deductible borne by the insured
-- >            + sublimit capped reduction
-- >            + uninsured excess
-- >            + unplaced layer retention
-- >            + total market recoveries
--
-- 'claimReconciles' checks that, and that each layer's market recoveries add
-- up to the layer's recovery.
--
-- Rules this module settles (so the broker can see them):
--
-- * Stacked layers (Primary, Excess of Loss, Deductible Buy Down) must not
--   overlap each other, because the loss would be paid twice. A vertical
--   Quota Share may run alongside the stack: on any slice, the slice shares of
--   the layers covering it must total no more than 100%, or the tower is
--   refused. Gaps are allowed; the loss in a gap, and the part of a slice that
--   no layer covers, is uninsured.
-- * A Quota Share's band is not added to the stack's. A 20% Quota Share across
--   50m xs 0 with an 80% stack across the same 50m has a programme limit of
--   50m. Each slice's loss is split between the layers covering it by their
--   slice shares, to the cent (the odd cent goes to the largest share), and
--   each layer's markets then take their signed shares of the layer's part.
-- * Liability is several. Each market pays its signed share of the layer
--   loss. If a layer is signed to less than 100%, the unsigned part of the
--   layer loss is not paid by anyone: it is the unplaced layer retention, and
--   'LayerNotFullySigned' warns the broker.
-- * All layers must be in the account currency. Nothing is converted.
--
-- Haskell view: 'TowerLayer' can only be built with 'mkTowerLayer'. The whole
-- calculation is one pure function, 'recoverClaim', that returns either a
-- readable 'ClaimError' or a 'ClaimResult'. The annual aggregate state is
-- handed in and a new one handed back.
module Workbench.ClaimRecovery
  ( -- * The tower as it responds
    TowerLayer
  , mkTowerLayer
  , towerLayerLayer
  , towerLayerLines
    -- * The claim
  , ClaimInput (..)
  , ClaimResult (..)
  , LayerRecovery (..)
  , MarketRecovery (..)
  , ClaimWarning (..)
  , ClaimError (..)
  , DeductibleWording (..)
  , PerilLoss (..)
  , OccurrenceInput (..)
  , PerilOutcome (..)
  , recoverClaim
  , recoverOccurrence
    -- * Checks
  , claimReconciles
  ) where

import Data.Bifunctor (first)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time (Day)
import Workbench.Currency
import Workbench.Deductible
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Peril

-- ---------------------------------------------------------------------------
-- The tower as it responds

-- | One layer of the bound tower together with the lines signed on it.
-- The lines carry each carrier's signed share of the layer.
data TowerLayer = TowerLayer
  { towerLayerStoredLayer :: Layer
  , towerLayerStoredLines :: [Line]
  }
  deriving (Eq, Show)

-- | A layer that can respond to a claim needs at least one signed line:
-- a layer with nobody signed on it has nobody to pay.
mkTowerLayer :: Layer -> [Line] -> Either ClaimError TowerLayer
mkTowerLayer layer allLines
  | null signedLines = Left (LayerHasNoSignedLines (layerAttachment layer) (layerLimit layer))
  | otherwise = Right (TowerLayer {towerLayerStoredLayer = layer, towerLayerStoredLines = signedLines})
  where
    signedLines :: [Line]
    signedLines = [line | line <- allLines, lineSigned line > Percent 0]

-- | The layer: its attachment, limit and type.
towerLayerLayer :: TowerLayer -> Layer
towerLayerLayer = towerLayerStoredLayer

-- | The lines that are signed on the layer (unsigned lines are dropped).
towerLayerLines :: TowerLayer -> [Line]
towerLayerLines = towerLayerStoredLines

-- ---------------------------------------------------------------------------
-- Input and result

-- | Everything one occurrence needs.
data ClaimInput = ClaimInput
  { claimInputAccountCurrency :: Currency
  , claimInputPeril :: Peril
  , claimInputDateOfLoss :: Day
  , claimInputPolicyInception :: Day
  , claimInputPolicyExpiry :: Day
  -- ^ The date of loss must fall in the period, both days included.
  , claimInputDeductibleRule :: DeductibleRule
  -- ^ The rule for this peril.
  , claimInputExposures :: [LocationExposure]
  -- ^ The SOV values, so percentage deductibles have their base.
  , claimInputLosses :: [LocationLoss]
  -- ^ The damage by location and unit.
  , claimInputPerilCover :: PerilCover
  -- ^ Programme limit and sublimits.
  , claimInputPeriodUse :: PolicyPeriodUse
  -- ^ What earlier occurrences in this policy period have eroded.
  , claimInputTower :: [TowerLayer]
  }

-- | How the policy treats two perils in one occurrence.
data DeductibleWording
  = HighestDeductibleApplies
  -- ^ Anti-stacking: only the single highest deductible applies to the whole
  -- occurrence.
  | SeparatePerPerilDeductible
  -- ^ Each peril bears its own deductible on its own loss.
  deriving (Eq, Show)

-- | The damage one peril did in an occurrence, with that peril's deductible
-- rule. Give each peril once; put all its locations in one list.
data PerilLoss = PerilLoss
  { perilLossPeril :: Peril
  , perilLossDeductibleRule :: DeductibleRule
  , perilLossLosses :: [LocationLoss]
  }

-- | A whole occurrence, such as one storm that did wind and flood damage.
data OccurrenceInput = OccurrenceInput
  { occurrenceInputAccountCurrency :: Currency
  , occurrenceInputDateOfLoss :: Day
  , occurrenceInputPolicyInception :: Day
  , occurrenceInputPolicyExpiry :: Day
  , occurrenceInputDeductibleWording :: DeductibleWording
  , occurrenceInputExposures :: [LocationExposure]
  , occurrenceInputPerilLosses :: [PerilLoss]
  , occurrenceInputPerilCover :: PerilCover
  , occurrenceInputPeriodUse :: PolicyPeriodUse
  , occurrenceInputTower :: [TowerLayer]
  }

-- | What happened to one peril's loss on its way to the tower.
data PerilOutcome = PerilOutcome
  { perilOutcomePeril :: Peril
  , perilOutcomeDeductibleDetail :: DeductibleOutcome
  -- ^ The peril's own deductible worked on its own loss.
  , perilOutcomeGrossLoss :: Money
  , perilOutcomeDeductibleBorne :: Money
  -- ^ The part of the occurrence deductible charged against this peril.
  , perilOutcomeNetAfterDeductible :: Money
  , perilOutcomeSublimitCappedReduction :: Money
  -- ^ What this peril's own sublimit cut off.
  , perilOutcomeLimitedBy :: RecoveryLimit
  , perilOutcomeRecovery :: Money
  }
  deriving (Eq, Show)

-- | One carrier's recovery.
data MarketRecovery = MarketRecovery
  { marketRecoveryMarket :: Text
  , marketRecoverySigned :: Percent
  -- ^ The carrier's signed share of the layer.
  , marketRecoveryAmount :: Money
  }
  deriving (Eq, Show)

-- | What one layer pays and how its markets share it.
data LayerRecovery = LayerRecovery
  { layerRecoveryLayer :: Layer
  , layerRecoveryAmount :: Money
  -- ^ The loss this layer is responsible for: the loss falling in its slice,
  -- times its slice share, at 100% of the layer's own signed lines.
  , layerRecoveryMarkets :: [MarketRecovery]
  , layerRecoveryUnplaced :: Money
  -- ^ The part of the layer loss nobody is signed for (nil when the layer is
  -- signed to 100%). The markets' amounts plus this equal 'layerRecoveryAmount'.
  }
  deriving (Eq, Show)

-- | Amber notes on a claim. They do not stop the calculation.
data ClaimWarning
  = LayerNotFullySigned Money Money Percent
  -- ^ Attachment, limit, and the total signed (under 100%). The unsigned
  -- part of any loss in the layer is unplaced retention.
  deriving (Eq, Show)

-- | The whole waterfall.
data ClaimResult = ClaimResult
  { claimResultGrossLoss :: Money
  , claimResultDeductibleBorne :: Money
  -- ^ Taken by the insured: never more than the loss.
  , claimResultNetAfterDeductible :: Money
  , claimResultSublimitCappedReduction :: Money
  -- ^ What the sublimit or programme limit cut off (nil when nothing did).
  , claimResultOverallAggregateReduction :: Money
  -- ^ What the overall policy aggregate cut off (nil when it did not bite).
  , claimResultLimitedBy :: RecoveryLimit
  , claimResultTotalInsuredRecovery :: Money
  , claimResultLayers :: [LayerRecovery]
  -- ^ Lowest attachment first.
  , claimResultUninsuredExcess :: Money
  -- ^ Recovery the layers did not pay: above the tower, or in a gap.
  , claimResultUnplacedRetention :: Money
  -- ^ Layer loss that nobody is signed for, across all layers.
  , claimResultTotalMarketRecovery :: Money
  , claimResultMarketTotals :: [(Text, Money)]
  -- ^ Each carrier's recovery across all layers, in order of first appearance.
  , claimResultPeriodUse :: PolicyPeriodUse
  -- ^ The period after this occurrence has eroded any aggregate.
  , claimResultPerilBreakdown :: [PerilOutcome]
  -- ^ One entry per peril in the occurrence, in the order given.
  , claimResultWarnings :: [ClaimWarning]
  }
  deriving (Eq, Show)

-- | Why a claim could not be worked.
data ClaimError
  = LayerHasNoSignedLines Money Money
  -- ^ Attachment and limit of the layer with nobody signed.
  | PolicyPeriodBackwards Day Day
  | DateOfLossOutsidePolicyPeriod Day Day Day
  -- ^ Date of loss, inception, expiry.
  | DeductibleRuleForOtherPeril Peril Peril
  -- ^ The peril of the claim, the peril of the rule.
  | LayerInOtherCurrency Currency Money Money
  -- ^ The account currency, and the attachment and limit of the layer.
  | TowerLayersOverlap Money Money Money
  -- ^ Attachment and top of the lower stacked layer, attachment of the one
  -- above it.
  | TowerSliceOversubscribed Money Money Percent
  -- ^ A slice (from, to) where the layers covering it take more than 100%
  -- of the loss between them, and the total they take.
  | OccurrenceHasNoPerils
  | PerilAppearsTwice Peril
  -- ^ Give each peril once, with all its locations in one list.
  | ClaimDeductibleProblem DeductibleError
  | ClaimPerilProblem PerilError
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The waterfall

-- | Work one single-peril occurrence through deductible, sublimit, tower and
-- markets. This is the multi-peril engine with one peril in it.
recoverClaim :: ClaimInput -> Either ClaimError ClaimResult
recoverClaim input =
  recoverOccurrence
    OccurrenceInput
      { occurrenceInputAccountCurrency = claimInputAccountCurrency input
      , occurrenceInputDateOfLoss = claimInputDateOfLoss input
      , occurrenceInputPolicyInception = claimInputPolicyInception input
      , occurrenceInputPolicyExpiry = claimInputPolicyExpiry input
      , occurrenceInputDeductibleWording = HighestDeductibleApplies
      , occurrenceInputExposures = claimInputExposures input
      , occurrenceInputPerilLosses =
          [ PerilLoss
              { perilLossPeril = claimInputPeril input
              , perilLossDeductibleRule = claimInputDeductibleRule input
              , perilLossLosses = claimInputLosses input
              }
          ]
      , occurrenceInputPerilCover = claimInputPerilCover input
      , occurrenceInputPeriodUse = claimInputPeriodUse input
      , occurrenceInputTower = claimInputTower input
      }

-- | Work one occurrence, possibly with several perils, through deductible,
-- sublimits, programme limit, tower and markets.
--
-- Insurance view, step by step:
--
-- 1. Each peril's deductible is worked out on its own loss (flat, or per
--    unit per location with minimum and maximum).
-- 2. The wording decides what the insured actually bears. Under
--    'HighestDeductibleApplies' only the single highest deductible is taken
--    off the occurrence, never two stacked. It is charged first against the
--    loss of the peril whose deductible it is, and any part of it beyond that
--    peril's loss runs on to the other perils, highest deductible first.
--    Under 'SeparatePerPerilDeductible' each peril bears its own.
-- 3. Each peril's net loss is capped by its own sublimit (per occurrence, or
--    what is left of its annual aggregate). Aggregates are eroded and carried
--    from one peril to the next.
-- 4. The perils' recoveries are added up and capped at the programme limit.
-- 5. If the policy has an overall policy aggregate, the total is capped
--    again at what is left of it for the period. What that cut off is shown
--    on its own ('claimResultOverallAggregateReduction').
-- 6. That total goes through the tower and the markets exactly as for a
--    single peril, and the overall aggregate is eroded by what was paid.
--    (Per-peril aggregates still erode before the combined caps in 4 and 5.)
recoverOccurrence :: OccurrenceInput -> Either ClaimError ClaimResult
recoverOccurrence input = do
  checkPolicyPeriod
    (occurrenceInputDateOfLoss input)
    (occurrenceInputPolicyInception input)
    (occurrenceInputPolicyExpiry input)
  checkPerilLosses (occurrenceInputPerilLosses input)
  checkTower (occurrenceInputAccountCurrency input) (occurrenceInputTower input)
  details <- calculateAllDeductibles input
  let shares = chargeDeductibles (occurrenceInputDeductibleWording input) details
  (perilOutcomes, periodUse) <-
    recoverPerils
      (occurrenceInputPerilCover input)
      (occurrenceInputPeriodUse input)
      (zip3 (occurrenceInputPerilLosses input) details shares)
  let grossLoss = sumMoney (map perilOutcomeGrossLoss perilOutcomes)
  let deductibleBorne = sumMoney (map perilOutcomeDeductibleBorne perilOutcomes)
  let netAfterDeductible = subtractMoney grossLoss deductibleBorne
  let perilRecoveries = sumMoney (map perilOutcomeRecovery perilOutcomes)
  let programmeCap = perilCoverProgrammeLimit (occurrenceInputPerilCover input)
  let afterProgrammeLimit = if perilRecoveries > programmeCap then programmeCap else perilRecoveries
  let overallRemaining = overallAggregateRemaining (occurrenceInputPerilCover input) (occurrenceInputPeriodUse input)
  let overallBit = maybe False (\remaining -> afterProgrammeLimit > remaining) overallRemaining
  let insuredRecovery = maybe afterProgrammeLimit (min afterProgrammeLimit) overallRemaining
  let finalUse =
        case overallRemaining of
          Nothing -> periodUse
          Just _ -> erodeOverallAggregate insuredRecovery periodUse
  let sortedTower = sortOn (layerAttachment . towerLayerLayer) (occurrenceInputTower input)
  let layerResults = zipWith recoverLayer (towerLayerAmounts insuredRecovery sortedTower) sortedTower
  let layerLossTotal = sumMoney (map layerRecoveryAmount layerResults)
  let unplacedTotal = sumMoney (map layerRecoveryUnplaced layerResults)
  let marketTotal = subtractMoney layerLossTotal unplacedTotal
  pure
    ClaimResult
      { claimResultGrossLoss = grossLoss
      , claimResultDeductibleBorne = deductibleBorne
      , claimResultNetAfterDeductible = netAfterDeductible
      , claimResultSublimitCappedReduction = subtractMoney netAfterDeductible afterProgrammeLimit
      , claimResultOverallAggregateReduction = subtractMoney afterProgrammeLimit insuredRecovery
      , claimResultLimitedBy = overallLimit overallBit (perilRecoveries > programmeCap) perilOutcomes
      , claimResultTotalInsuredRecovery = insuredRecovery
      , claimResultLayers = layerResults
      , claimResultUninsuredExcess = subtractMoney insuredRecovery layerLossTotal
      , claimResultUnplacedRetention = unplacedTotal
      , claimResultTotalMarketRecovery = marketTotal
      , claimResultMarketTotals = marketTotals layerResults
      , claimResultPeriodUse = finalUse
      , claimResultPerilBreakdown = perilOutcomes
      , claimResultWarnings = concatMap layerWarning sortedTower
      }

-- | What limited the occurrence overall: the programme limit if it cut the
-- combined recovery, otherwise the first peril that was cut by its sublimit.
overallLimit :: Bool -> Bool -> [PerilOutcome] -> RecoveryLimit
overallLimit overallAggregateBit programmeLimitBit perilOutcomes
  | overallAggregateBit = LimitedByOverallPolicyAggregate
  | programmeLimitBit = LimitedByProgrammeLimit
  | otherwise =
      case [limit | limit <- map perilOutcomeLimitedBy perilOutcomes, limit /= NotLimited] of
        (first' : _) -> first'
        [] -> NotLimited

-- | The loss must fall inside the policy period.
checkPolicyPeriod :: Day -> Day -> Day -> Either ClaimError ()
checkPolicyPeriod lossDay inception expiry
  | expiry < inception = Left (PolicyPeriodBackwards inception expiry)
  | lossDay < inception || lossDay > expiry = Left (DateOfLossOutsidePolicyPeriod lossDay inception expiry)
  | otherwise = Right ()

-- | There must be at least one peril, each peril at most once, and each
-- deductible rule must be the one for its own peril.
checkPerilLosses :: [PerilLoss] -> Either ClaimError ()
checkPerilLosses [] = Left OccurrenceHasNoPerils
checkPerilLosses perilLosses = do
  mapM_ checkRule perilLosses
  checkNoRepeat (map perilLossPeril perilLosses)
  where
    checkRule :: PerilLoss -> Either ClaimError ()
    checkRule perilLoss =
      let rulePeril = deductiblePeril (perilLossDeductibleRule perilLoss)
       in if rulePeril /= perilLossPeril perilLoss
            then Left (DeductibleRuleForOtherPeril (perilLossPeril perilLoss) rulePeril)
            else Right ()

    checkNoRepeat :: [Peril] -> Either ClaimError ()
    checkNoRepeat [] = Right ()
    checkNoRepeat (peril : rest)
      | peril `elem` rest = Left (PerilAppearsTwice peril)
      | otherwise = checkNoRepeat rest

-- | The deductible of every peril, worked on its own loss.
calculateAllDeductibles :: OccurrenceInput -> Either ClaimError [DeductibleOutcome]
calculateAllDeductibles input = mapM calculateOne (occurrenceInputPerilLosses input)
  where
    calculateOne :: PerilLoss -> Either ClaimError DeductibleOutcome
    calculateOne perilLoss =
      first
        ClaimDeductibleProblem
        (calculateDeductible (perilLossDeductibleRule perilLoss) (occurrenceInputExposures input) (perilLossLosses perilLoss))

-- | How much of the deductible the insured bears against each peril's loss,
-- in the order the perils were given.
chargeDeductibles :: DeductibleWording -> [DeductibleOutcome] -> [Money]
chargeDeductibles SeparatePerPerilDeductible details = map outcomeDeductibleApplied details
chargeDeductibles HighestDeductibleApplies details =
  [lookupShare index | index <- [0 .. length details - 1]]
  where
    involved :: [(Int, DeductibleOutcome)]
    involved = [(index, detail) | (index, detail) <- zip [0 ..] details, outcomeTotalLoss detail > zeroMoney]

    highest :: Money
    highest = maximum (zeroMoney : [outcomeDeductibleCalculated detail | (_, detail) <- involved])

    -- The highest deductible, shared out below. 'spread' never charges a
    -- peril more than its own loss, so the total can never pass the loss.
    toCharge :: Money
    toCharge = highest

    -- Highest deductible first; the sort is stable so ties keep input order.
    chargeOrder :: [(Int, DeductibleOutcome)]
    chargeOrder = sortOn (Down . outcomeDeductibleCalculated . snd) involved

    shares :: [(Int, Money)]
    shares = spread toCharge chargeOrder

    spread :: Money -> [(Int, DeductibleOutcome)] -> [(Int, Money)]
    spread _ [] = []
    spread remaining ((index, detail) : rest) =
      let loss = outcomeTotalLoss detail
          taken = if remaining > loss then loss else remaining
       in (index, taken) : spread (subtractMoney remaining taken) rest

    lookupShare :: Int -> Money
    lookupShare index =
      case [amount | (shareIndex, amount) <- shares, shareIndex == index] of
        (amount : _) -> amount
        [] -> zeroMoney

-- | Apply each peril's sublimit to its net loss, carrying the annual
-- aggregates from one peril to the next.
recoverPerils ::
  PerilCover ->
  PolicyPeriodUse ->
  [(PerilLoss, DeductibleOutcome, Money)] ->
  Either ClaimError ([PerilOutcome], PolicyPeriodUse)
recoverPerils _ use [] = Right ([], use)
recoverPerils cover use ((perilLoss, detail, borne) : rest) = do
  let gross = outcomeTotalLoss detail
  let net = subtractMoney gross borne
  recovery <- first ClaimPerilProblem (recoverLoss cover (perilLossPeril perilLoss) net use)
  (others, finalUse) <- recoverPerils cover (recoveryPeriodUse recovery) rest
  let outcome =
        PerilOutcome
          { perilOutcomePeril = perilLossPeril perilLoss
          , perilOutcomeDeductibleDetail = detail
          , perilOutcomeGrossLoss = gross
          , perilOutcomeDeductibleBorne = borne
          , perilOutcomeNetAfterDeductible = net
          , perilOutcomeSublimitCappedReduction = subtractMoney net (recoveryAmount recovery)
          , perilOutcomeLimitedBy = recoveryLimitedBy recovery
          , perilOutcomeRecovery = recoveryAmount recovery
          }
  pure (outcome : others, finalUse)

-- | One currency, no stacked layers on top of each other, and no slice taken
-- for more than 100% by the layers covering it.
checkTower :: Currency -> [TowerLayer] -> Either ClaimError ()
checkTower account layers = do
  mapM_ checkCurrency layers
  checkNoOverlap (sortOn (layerAttachment . towerLayerLayer) (filter isStacked layers))
  case firstOversubscribedSlice (map towerLayerLayer layers) of
    Just (from, to, total) -> Left (TowerSliceOversubscribed from to total)
    Nothing -> Right ()
  where
    -- A Quota Share runs vertically alongside the stack, so it is not part
    -- of the stacked-overlap check.
    isStacked :: TowerLayer -> Bool
    isStacked tower = layerType (towerLayerLayer tower) /= QuotaShare

    checkCurrency :: TowerLayer -> Either ClaimError ()
    checkCurrency tower =
      let layer = towerLayerLayer tower
       in if layerCurrency account layer == account
            then Right ()
            else Left (LayerInOtherCurrency account (layerAttachment layer) (layerLimit layer))

-- | In order of attachment, each layer must start at or above the top of the
-- one below it.
checkNoOverlap :: [TowerLayer] -> Either ClaimError ()
checkNoOverlap (lower : upper : rest)
  | layerAttachment (towerLayerLayer upper) < layerTop (towerLayerLayer lower) =
      Left
        ( TowerLayersOverlap
            (layerAttachment (towerLayerLayer lower))
            (layerTop (towerLayerLayer lower))
            (layerAttachment (towerLayerLayer upper))
        )
  | otherwise = checkNoOverlap (upper : rest)
checkNoOverlap _ = Right ()

-- | The slice of a recovery that falls between two points: whatever is above
-- the lower point, never more than the height of the slice.
lossInSlice :: Money -> (Money, Money) -> Money
lossInSlice recovered (from, to)
  | aboveFrom <= zeroMoney = zeroMoney
  | aboveFrom >= height = height
  | otherwise = aboveFrom
  where
    aboveFrom :: Money
    aboveFrom = subtractMoney recovered from

    height :: Money
    height = subtractMoney to from

-- | What each layer is responsible for, for a given total recovery, in the
-- order the layers were given.
--
-- Insurance view: the tower is cut into slices at every attachment point and
-- top. The loss in each slice is shared between the layers covering that
-- slice by their slice shares: a lone layer at 100% takes it all, a 20% Quota
-- Share and an 80% Primary take a fifth and four fifths. The part of a slice
-- that the shares do not cover is nobody's: it stays with the insured as
-- uninsured excess. Each slice is split to the cent, so the layers never add
-- up to more than the recovery.
towerLayerAmounts :: Money -> [TowerLayer] -> [Money]
towerLayerAmounts recovered towers =
  [sumMoney [amount | (index, amount) <- allocations, index == wanted] | (wanted, _) <- indexed]
  where
    indexed :: [(Int, TowerLayer)]
    indexed = zip [0 ..] towers

    allocations :: [(Int, Money)]
    allocations = concatMap allocateSlice (sliceSegments (map towerLayerLayer towers))

    allocateSlice :: (Money, Money) -> [(Int, Money)]
    allocateSlice segment =
      let covering = [(index, layerSliceShare (towerLayerLayer tower)) | (index, tower) <- indexed, layerCoversSegment segment (towerLayerLayer tower)]
          covered = roundToCents (moneyTimesPercent (lossInSlice recovered segment) (sumPercent (map snd covering)))
       in splitMoney covered covering

-- | A layer's recovery, given what it is responsible for, shared between its
-- carriers.
recoverLayer :: Money -> TowerLayer -> LayerRecovery
recoverLayer amount tower =
  LayerRecovery
    { layerRecoveryLayer = layer
    , layerRecoveryAmount = amount
    , layerRecoveryMarkets =
        [ MarketRecovery
            { marketRecoveryMarket = lineMarket line
            , marketRecoverySigned = lineSigned line
            , marketRecoveryAmount = share
            }
        | (line, share) <- splitMoney placedAmount [(l, lineSigned l) | l <- towerLayerLines tower]
        ]
    , layerRecoveryUnplaced = subtractMoney amount placedAmount
    }
  where
    layer :: Layer
    layer = towerLayerLayer tower

    signedTotal :: Percent
    signedTotal = sumPercent (map lineSigned (towerLayerLines tower))

    -- The signed share of the layer's part, to the cent. Exactly the amount
    -- when the layer is signed to 100%.
    placedAmount :: Money
    placedAmount = roundToCents (moneyTimesPercent amount signedTotal)

-- | A layer signed below 100% gets an amber note.
layerWarning :: TowerLayer -> [ClaimWarning]
layerWarning tower =
  if signedTotal < Percent 100
    then [LayerNotFullySigned (layerAttachment layer) (layerLimit layer) signedTotal]
    else []
  where
    layer :: Layer
    layer = towerLayerLayer tower

    signedTotal :: Percent
    signedTotal = sumPercent (map lineSigned (towerLayerLines tower))

-- | Each carrier's recovery added up across layers, in order of first
-- appearance.
marketTotals :: [LayerRecovery] -> [(Text, Money)]
marketTotals layerResults = foldl addMarket [] allMarkets
  where
    allMarkets :: [MarketRecovery]
    allMarkets = concatMap layerRecoveryMarkets layerResults

    addMarket :: [(Text, Money)] -> MarketRecovery -> [(Text, Money)]
    addMarket totals market =
      let name = marketRecoveryMarket market
          amount = marketRecoveryAmount market
       in if any ((== name) . fst) totals
            then [(n, if n == name then addMoney total amount else total) | (n, total) <- totals]
            else totals ++ [(name, amount)]

-- ---------------------------------------------------------------------------
-- Checks

-- | The claim accounting invariant: every dollar of the gross loss is the
-- insured's deductible, a sublimit or programme-limit cut, an overall
-- aggregate cut, uninsured excess, unplaced retention or a market recovery, and each layer's market
-- recoveries plus its unplaced part add up to the layer's loss.
claimReconciles :: ClaimResult -> Bool
claimReconciles result = wholeLossAccountedFor && everyLayerSplitsExactly
  where
    wholeLossAccountedFor :: Bool
    wholeLossAccountedFor =
      sumMoney
        [ claimResultDeductibleBorne result
        , claimResultSublimitCappedReduction result
        , claimResultOverallAggregateReduction result
        , claimResultUninsuredExcess result
        , claimResultUnplacedRetention result
        , claimResultTotalMarketRecovery result
        ]
        == claimResultGrossLoss result

    everyLayerSplitsExactly :: Bool
    everyLayerSplitsExactly =
      and
        [ addMoney (sumMoney (map marketRecoveryAmount (layerRecoveryMarkets layerResult))) (layerRecoveryUnplaced layerResult)
            == layerRecoveryAmount layerResult
        | layerResult <- claimResultLayers result
        ]
