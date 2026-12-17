{-# LANGUAGE OverloadedStrings #-}

-- | Perils and sublimits.
--
-- Insurance view: a property programme responds to a list of perils, and
-- the slip can cap what it pays for some of them. A __sublimit__ is such a
-- cap, for example "Flood $5,000,000 annual aggregate". It sits __inside__
-- the programme limit. It is never extra limit on top of the tower, so the
-- most the programme can pay for a peril is the smaller of the programme
-- limit and the sublimit.
--
-- Two kinds of sublimit are modelled:
--
-- * __Per occurrence__: caps what one loss event can recover for the peril.
-- * __Annual aggregate__: caps what all loss events in the policy period can
--   recover for the peril, added up. Every policy period (every renewal)
--   starts with its full aggregate: see 'startPolicyPeriod'.
--
-- The amount to cap is the loss __after__ the deductible (see
-- "Workbench.Deductible"). The programme limit is read here as a limit for
-- one occurrence, which is how a property tower normally responds.
--
-- Haskell view: a 'Sublimit' and a 'PerilCover' can only be built through
-- their smart constructors, which return @Either PerilError@ with a readable
-- reason, so a sublimit above the programme limit cannot exist. The
-- aggregate used so far lives in a separate 'PolicyPeriodUse' value that is
-- handed in and handed back, so nothing is changed behind your back.
--
-- A policy can also carry an __overall policy aggregate__: the most the
-- whole policy period can pay across every peril and every occurrence added
-- together. It is a separate cap from the per-peril annual aggregates and
-- sits above them. It cannot be smaller than one occurrence's programme
-- limit, because the policy could then never pay a full-limit loss.
module Workbench.Peril
  ( -- * Perils
    Peril (..)
  , perilLabel
  , allPerils
    -- * Sublimits
  , SublimitBasis (..)
  , sublimitBasisLabel
  , Sublimit
  , sublimitPeril
  , sublimitBasis
  , sublimitAmount
  , mkSublimit
    -- * The cover for a programme
  , PerilCover
  , perilCoverProgrammeLimit
  , perilCoverSublimits
  , perilCoverOverallAggregate
  , mkPerilCover
  , withOverallPolicyAggregate
    -- * A policy period
  , PolicyPeriodUse
  , startPolicyPeriod
  , restorePolicyPeriodUse
  , aggregateUsed
  , aggregateRemaining
  , overallAggregateUsed
  , overallAggregateRemaining
  , erodeOverallAggregate
    -- * What a loss recovers
  , RecoveryLimit (..)
  , Recovery (..)
  , recoverLoss
    -- * Errors
  , PerilError (..)
  ) where

import Data.List (nub)
import Data.Text (Text)
import Workbench.Money

-- | The perils a commercial property programme is priced and deducted by.
data Peril
  = PerilAllOtherPerils
  -- ^ AOP: everything not named below.
  | PerilNamedWindstorm
  | PerilEarthquake
  | PerilFlood
  | PerilConvectiveStorm
  -- ^ Convective Storm, also written Wind and Hail.
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name a broker uses for the peril on a slip.
perilLabel :: Peril -> Text
perilLabel peril =
  case peril of
    PerilAllOtherPerils -> "All Other Perils (AOP)"
    PerilNamedWindstorm -> "Named Windstorm"
    PerilEarthquake -> "Earthquake"
    PerilFlood -> "Flood"
    PerilConvectiveStorm -> "Convective Storm"

-- | Every peril, in slip order.
allPerils :: [Peril]
allPerils = [minBound .. maxBound]

-- | How a sublimit is counted.
data SublimitBasis
  = SublimitPerOccurrence
  | SublimitAnnualAggregate
  deriving (Eq, Ord, Show)

-- | The wording used on a slip.
sublimitBasisLabel :: SublimitBasis -> Text
sublimitBasisLabel basis =
  case basis of
    SublimitPerOccurrence -> "per occurrence"
    SublimitAnnualAggregate -> "annual aggregate"

-- | A cap on recovery for one peril. Built only with 'mkSublimit'.
data Sublimit = Sublimit
  { sublimitStoredPeril :: Peril
  , sublimitStoredBasis :: SublimitBasis
  , sublimitStoredAmount :: Money
  }
  deriving (Eq, Show)

-- | The peril the sublimit caps.
sublimitPeril :: Sublimit -> Peril
sublimitPeril = sublimitStoredPeril

-- | Per occurrence or annual aggregate.
sublimitBasis :: Sublimit -> SublimitBasis
sublimitBasis = sublimitStoredBasis

-- | The cap, in money.
sublimitAmount :: Sublimit -> Money
sublimitAmount = sublimitStoredAmount

-- | Build a sublimit. A sublimit of nil or less would mean no cover at all,
-- which is an exclusion and not a sublimit, so it is refused. The amount is
-- rounded to the cent like every other money figure.
mkSublimit :: Peril -> SublimitBasis -> Money -> Either PerilError Sublimit
mkSublimit peril basis amount
  | amount <= zeroMoney = Left (SublimitMustBePositive peril amount)
  | otherwise = Right (Sublimit peril basis (roundToCents amount))

-- | The programme limit and the sublimits inside it.
data PerilCover = PerilCover
  { perilCoverStoredLimit :: Money
  , perilCoverStoredSublimits :: [Sublimit]
  , perilCoverStoredOverallAggregate :: Maybe Money
  }
  deriving (Eq, Show)

-- | The programme limit (the most one occurrence can recover).
perilCoverProgrammeLimit :: PerilCover -> Money
perilCoverProgrammeLimit = perilCoverStoredLimit

-- | The sublimits, in the order they were given.
perilCoverSublimits :: PerilCover -> [Sublimit]
perilCoverSublimits = perilCoverStoredSublimits

-- | The overall policy aggregate, if the policy has one: the most the whole
-- policy period can pay in total.
perilCoverOverallAggregate :: PerilCover -> Maybe Money
perilCoverOverallAggregate = perilCoverStoredOverallAggregate

-- | Put an overall policy aggregate on a cover. It must be above nil and at
-- least the programme limit (a policy year cannot pay less than one
-- full-limit occurrence). Without this call the policy has no overall
-- aggregate.
withOverallPolicyAggregate :: Money -> PerilCover -> Either PerilError PerilCover
withOverallPolicyAggregate aggregate cover
  | aggregate <= zeroMoney = Left (OverallAggregateMustBePositive aggregate)
  | roundToCents aggregate < perilCoverProgrammeLimit cover =
      Left (OverallAggregateBelowProgrammeLimit aggregate (perilCoverProgrammeLimit cover))
  | otherwise = Right cover {perilCoverStoredOverallAggregate = Just (roundToCents aggregate)}

-- | Put sublimits inside a programme limit.
--
-- Rules: the programme limit is above nil; no sublimit is above the
-- programme limit (a sublimit is a cap inside the limit, never extra limit);
-- a peril has at most one sublimit of each kind.
mkPerilCover :: Money -> [Sublimit] -> Either PerilError PerilCover
mkPerilCover limit sublimits
  | limit <= zeroMoney = Left (ProgrammeLimitMustBePositive limit)
  | otherwise =
      case [s | s <- sublimits, sublimitAmount s > limit] of
        (tooBig : _) -> Left (SublimitAboveProgrammeLimit (sublimitPeril tooBig) (sublimitAmount tooBig) limit)
        [] ->
          let keys = [(sublimitPeril s, sublimitBasis s) | s <- sublimits]
           in case [key | (index, key) <- zip [0 :: Int ..] keys, key `elem` take index keys] of
                ((peril, basis) : _) -> Left (DuplicateSublimit peril basis)
                [] -> Right (PerilCover (roundToCents limit) sublimits Nothing)

-- | What has been recovered against each annual aggregate sublimit so far in
-- one policy period.
data PolicyPeriodUse = PolicyPeriodUse [(Peril, Money)] Money
  deriving (Eq, Show)

-- | A new policy period (inception or renewal): every aggregate is full
-- again, because nothing has been recovered yet.
startPolicyPeriod :: PolicyPeriodUse
startPolicyPeriod = PolicyPeriodUse [] zeroMoney

-- | Rebuild the aggregates used so far in a policy period from figures held
-- elsewhere (a stored claims ledger, or a client that sends back what the
-- last claim returned). Nothing recovered can be negative. A peril listed
-- twice has its amounts added together.
restorePolicyPeriodUse :: [(Peril, Money)] -> Money -> Either PerilError PolicyPeriodUse
restorePolicyPeriodUse perilsUsed overallUsed
  | (_, negativeAmount) : _ <- filter ((< zeroMoney) . snd) perilsUsed = Left (LossCannotBeNegative negativeAmount)
  | overallUsed < zeroMoney = Left (LossCannotBeNegative overallUsed)
  | otherwise =
      Right
        ( PolicyPeriodUse
            [ (peril, sumMoney [amount | (other, amount) <- perilsUsed, other == peril])
            | peril <- allPerils
            , peril `elem` map fst perilsUsed
            ]
            (roundToCents overallUsed)
        )

-- | Recovered so far against the peril's annual aggregate.
aggregateUsed :: Peril -> PolicyPeriodUse -> Money
aggregateUsed peril (PolicyPeriodUse used _) =
  case [amount | (usedPeril, amount) <- used, usedPeril == peril] of
    (amount : _) -> amount
    [] -> zeroMoney

-- | Recovered so far against the overall policy aggregate.
overallAggregateUsed :: PolicyPeriodUse -> Money
overallAggregateUsed (PolicyPeriodUse _ total) = total

-- | What is left of the overall policy aggregate, or 'Nothing' when the
-- policy has none.
overallAggregateRemaining :: PerilCover -> PolicyPeriodUse -> Maybe Money
overallAggregateRemaining cover use =
  case perilCoverOverallAggregate cover of
    Nothing -> Nothing
    Just aggregate -> Just (nonNegative (subtractMoney aggregate (overallAggregateUsed use)))

-- | Erode the overall policy aggregate by what the occurrence paid.
erodeOverallAggregate :: Money -> PolicyPeriodUse -> PolicyPeriodUse
erodeOverallAggregate amount (PolicyPeriodUse used total) = PolicyPeriodUse used (addMoney total amount)

-- | What is left of the peril's annual aggregate, or 'Nothing' when the peril
-- has no annual aggregate sublimit.
aggregateRemaining :: PerilCover -> Peril -> PolicyPeriodUse -> Maybe Money
aggregateRemaining cover peril use =
  case findSublimit cover peril SublimitAnnualAggregate of
    Nothing -> Nothing
    Just sublimit -> Just (nonNegative (subtractMoney (sublimitAmount sublimit) (aggregateUsed peril use)))

-- | What held a recovery down.
data RecoveryLimit
  = NotLimited
  -- ^ The whole loss after deductible was recovered.
  | LimitedByProgrammeLimit
  | LimitedByOccurrenceSublimit
  | LimitedByAggregateSublimit
  | LimitedByOverallPolicyAggregate
  -- ^ What was left of the overall policy aggregate for the whole period.
  deriving (Eq, Show)

-- | The result of one loss event.
data Recovery = Recovery
  { recoveryAmount :: Money
  -- ^ What the programme pays for this occurrence.
  , recoveryLimitedBy :: RecoveryLimit
  , recoveryPeriodUse :: PolicyPeriodUse
  -- ^ The period after this occurrence has eroded any aggregate.
  }
  deriving (Eq, Show)

-- | What the programme pays for one loss event, given the loss after the
-- deductible. The caps that apply are the programme limit, the peril's per
-- occurrence sublimit and what is left of the peril's annual aggregate; the
-- smallest wins. When a sublimit and the programme limit are the same size
-- the sublimit is reported, because it is the more specific wording.
-- Only an annual aggregate is eroded by the recovery.
recoverLoss :: PerilCover -> Peril -> Money -> PolicyPeriodUse -> Either PerilError Recovery
recoverLoss cover peril lossAfterDeductible use
  | lossAfterDeductible < zeroMoney = Left (LossCannotBeNegative lossAfterDeductible)
  | otherwise =
      let caps = applicableCaps cover peril use
          smallest = minimum (map fst caps)
          limitedBy = [cause | (amount, cause) <- caps, amount == smallest]
          paid = if lossAfterDeductible <= smallest then lossAfterDeductible else smallest
          reason =
            if lossAfterDeductible <= smallest
              then NotLimited
              else case limitedBy of
                (first : _) -> first
                [] -> NotLimited
          newUse =
            case findSublimit cover peril SublimitAnnualAggregate of
              Nothing -> use
              Just _ -> addToAggregate peril paid use
       in Right (Recovery paid reason newUse)

-- | The caps in force for one occurrence, most specific first, so a tie is
-- reported as the sublimit and not the programme limit.
applicableCaps :: PerilCover -> Peril -> PolicyPeriodUse -> [(Money, RecoveryLimit)]
applicableCaps cover peril use =
  [(remaining, LimitedByAggregateSublimit) | Just remaining <- [aggregateRemaining cover peril use]]
    ++ [(sublimitAmount s, LimitedByOccurrenceSublimit) | Just s <- [findSublimit cover peril SublimitPerOccurrence]]
    ++ [(perilCoverProgrammeLimit cover, LimitedByProgrammeLimit)]

-- | The sublimit of this peril and kind, if the cover has one.
findSublimit :: PerilCover -> Peril -> SublimitBasis -> Maybe Sublimit
findSublimit cover peril basis =
  case [s | s <- perilCoverSublimits cover, sublimitPeril s == peril, sublimitBasis s == basis] of
    (found : _) -> Just found
    [] -> Nothing

-- | Add a recovery to the peril's aggregate used.
addToAggregate :: Peril -> Money -> PolicyPeriodUse -> PolicyPeriodUse
addToAggregate peril amount (PolicyPeriodUse used total) =
  let others = [entry | entry@(usedPeril, _) <- used, usedPeril /= peril]
      before = aggregateUsed peril (PolicyPeriodUse used total)
   in PolicyPeriodUse (nub (others ++ [(peril, addMoney before amount)])) total

-- | Nil if the amount is below nil.
nonNegative :: Money -> Money
nonNegative amount = if amount < zeroMoney then zeroMoney else amount

-- | Why a sublimit, a cover or a recovery was refused.
data PerilError
  = SublimitMustBePositive Peril Money
  | ProgrammeLimitMustBePositive Money
  | SublimitAboveProgrammeLimit Peril Money Money
  -- ^ Peril, the sublimit, the programme limit.
  | DuplicateSublimit Peril SublimitBasis
  | OverallAggregateMustBePositive Money
  | OverallAggregateBelowProgrammeLimit Money Money
  -- ^ The overall policy aggregate, then the programme limit it is below.
  | LossCannotBeNegative Money
  deriving (Eq, Show)
