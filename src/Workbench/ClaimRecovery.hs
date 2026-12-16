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
--    pays what falls between its attachment and its top, up to its limit.
--    Anything the layers do not pay (above the top of the tower, or in a gap
--    between layers) is the __uninsured excess__ and stays with the insured.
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
-- * The tower must not overlap: two layers covering the same slice (for
--   example a Primary and a Quota Share both attaching at zero) are refused,
--   because the loss would be paid twice. Gaps are allowed; the loss in a gap
--   is uninsured.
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
  , recoverClaim
    -- * Checks
  , claimReconciles
  ) where

import Data.Bifunctor (first)
import Data.List (sortOn)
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
  -- ^ The loss falling in the layer, at 100% of the layer.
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
  , claimResultDeductibleDetail :: DeductibleOutcome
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
  -- ^ Attachment and top of the lower layer, attachment of the one above it.
  | ClaimDeductibleProblem DeductibleError
  | ClaimPerilProblem PerilError
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The waterfall

-- | Work one occurrence through deductible, sublimit, tower and markets.
recoverClaim :: ClaimInput -> Either ClaimError ClaimResult
recoverClaim input = do
  checkPolicyPeriod input
  checkRulePeril input
  checkTower input
  outcome <-
    first
      ClaimDeductibleProblem
      (calculateDeductible (claimInputDeductibleRule input) (claimInputExposures input) (claimInputLosses input))
  let netAfterDeductible = outcomePayableAfterDeductible outcome
  recovery <-
    first
      ClaimPerilProblem
      (recoverLoss (claimInputPerilCover input) (claimInputPeril input) netAfterDeductible (claimInputPeriodUse input))
  let insuredRecovery = recoveryAmount recovery
  let sortedTower = sortOn (layerAttachment . towerLayerLayer) (claimInputTower input)
  let layerResults = map (recoverLayer insuredRecovery) sortedTower
  let layerLossTotal = sumMoney (map layerRecoveryAmount layerResults)
  let unplacedTotal = sumMoney (map layerRecoveryUnplaced layerResults)
  let marketTotal = subtractMoney layerLossTotal unplacedTotal
  pure
    ClaimResult
      { claimResultGrossLoss = outcomeTotalLoss outcome
      , claimResultDeductibleBorne = outcomeDeductibleApplied outcome
      , claimResultNetAfterDeductible = netAfterDeductible
      , claimResultSublimitCappedReduction = subtractMoney netAfterDeductible insuredRecovery
      , claimResultLimitedBy = recoveryLimitedBy recovery
      , claimResultTotalInsuredRecovery = insuredRecovery
      , claimResultLayers = layerResults
      , claimResultUninsuredExcess = subtractMoney insuredRecovery layerLossTotal
      , claimResultUnplacedRetention = unplacedTotal
      , claimResultTotalMarketRecovery = marketTotal
      , claimResultMarketTotals = marketTotals layerResults
      , claimResultPeriodUse = recoveryPeriodUse recovery
      , claimResultDeductibleDetail = outcome
      , claimResultWarnings = concatMap layerWarning sortedTower
      }

-- | The loss must fall inside the policy period.
checkPolicyPeriod :: ClaimInput -> Either ClaimError ()
checkPolicyPeriod input
  | expiry < inception = Left (PolicyPeriodBackwards inception expiry)
  | lossDay < inception || lossDay > expiry = Left (DateOfLossOutsidePolicyPeriod lossDay inception expiry)
  | otherwise = Right ()
  where
    inception :: Day
    inception = claimInputPolicyInception input

    expiry :: Day
    expiry = claimInputPolicyExpiry input

    lossDay :: Day
    lossDay = claimInputDateOfLoss input

-- | The deductible rule must be the one for the peril that caused the loss.
checkRulePeril :: ClaimInput -> Either ClaimError ()
checkRulePeril input
  | rulePeril /= claimInputPeril input = Left (DeductibleRuleForOtherPeril (claimInputPeril input) rulePeril)
  | otherwise = Right ()
  where
    rulePeril :: Peril
    rulePeril = deductiblePeril (claimInputDeductibleRule input)

-- | One currency, and no layers on top of each other.
checkTower :: ClaimInput -> Either ClaimError ()
checkTower input = do
  mapM_ checkCurrency (claimInputTower input)
  checkNoOverlap (sortOn (layerAttachment . towerLayerLayer) (claimInputTower input))
  where
    account :: Currency
    account = claimInputAccountCurrency input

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

-- | What one layer pays for a given total recovery: whatever falls between
-- its attachment and its top, never more than its limit.
layerPays :: Money -> Layer -> Money
layerPays recovered layer
  | aboveAttachment <= zeroMoney = zeroMoney
  | aboveAttachment >= layerLimit layer = layerLimit layer
  | otherwise = aboveAttachment
  where
    aboveAttachment :: Money
    aboveAttachment = subtractMoney recovered (layerAttachment layer)

-- | The layer's recovery, shared between its carriers.
recoverLayer :: Money -> TowerLayer -> LayerRecovery
recoverLayer recovered tower =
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

    amount :: Money
    amount = layerPays recovered layer

    signedTotal :: Percent
    signedTotal = sumPercent (map lineSigned (towerLayerLines tower))

    -- The signed share of the layer loss, to the cent. Exactly the amount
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
-- insured's deductible, a sublimit cut, uninsured excess or a market
-- recovery, unplaced retention or market recovery, and each layer's market
-- recoveries plus its unplaced part add up to the layer's loss.
claimReconciles :: ClaimResult -> Bool
claimReconciles result = wholeLossAccountedFor && everyLayerSplitsExactly
  where
    wholeLossAccountedFor :: Bool
    wholeLossAccountedFor =
      sumMoney
        [ claimResultDeductibleBorne result
        , claimResultSublimitCappedReduction result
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
