{-# LANGUAGE OverloadedStrings #-}

-- | What is in force on a Bound policy period, worked out from what was
-- bound and the Agreed endorsements.
--
-- Insurance view: the record of what was bound is never overwritten. Every
-- figure "in force" is calculated again, each time it is shown, from
--
-- > as bound  +  the Agreed endorsements, oldest effective date first
--
-- so withdrawing a confirmation puts the figures back by itself.
--
-- * __Premium in force__ = premium as bound, plus additional premiums, less
--   return premiums of the Agreed endorsements.
-- * __Earnings in force__ = earnings as bound, plus the net endorsement
--   premium at the MRC's brokerage rate. The rate is never typed on an
--   endorsement. On a Fee account endorsement premium moves nothing; on a
--   Capped Brokerage account the cap still applies to the total.
-- * __Limit, attachment, slice share and expiry__ follow the Agreed
--   endorsements. The limit is the layer's whole band; the __effective
--   limit__ is what it participates in, the limit times the slice share to
--   the cent (a 20% share of 50,000,000 is 10,000,000). An Agreed endorsement
--   to 30% makes it 15,000,000, and withdrawing it puts both back.
-- * __Lines.__ A leaving line reads Cancelled and is kept. A change of
--   share ends the old line and starts a new one under a new reference. If
--   the lines in force no longer total the MRC's order the MRC is flagged
--   "not fully placed since", never blocked.
-- * __A cancelled MRC__ reads Cancelled from its effective date; the
--   period is Cancelled when every MRC is.
--
-- "Premium as bound" here is premium placed (the 100% premium times the
-- signed total, as worked out by "Workbench.Pricing"), because that is what
-- carriers were actually paid. When every layer is signed to 100% it equals
-- the MRC's 100% premium.
module Workbench.PostBind.InForce
  ( -- * What was bound
    BoundLine (..)
  , BoundMrc (..)
  , boundMrcFrom
    -- * One MRC in force
  , LineStanding (..)
  , LineInForce (..)
  , MrcInForce (..)
  , mrcInForce
  , SliceShareChange (..)
  , sliceShareHistory
  , linesInForceAt
  , currentLineIds
  , endorsementPremiumSplit
    -- * The whole period
  , PeriodView (..)
  , periodView
  , periodStatusOn
  , expiryInForceOf
  , TivInForce (..)
  , tivInForce
  , partiesInForce
  , cancellationPartAgreed
  ) where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (Day)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.PostBind
import Workbench.Pricing
import Workbench.Sanctions (ClientParties)

-- | A line as it was bound: its reference, market, role and signed share.
data BoundLine = BoundLine
  { boundLineId :: LineId
  , boundLineMarket :: Text
  , boundLineRole :: LineRole
  , boundLineShare :: Percent
  }
  deriving (Eq, Show)

-- | An MRC as it was bound.
data BoundMrc = BoundMrc
  { boundMrcId :: MrcId
  , boundMrcCurrency :: Currency
  , boundMrcLimit :: Money
  , boundMrcAttachment :: Money
  , boundMrcSliceShare :: Percent
  -- ^ The share of its slice the layer covered as bound (100% for most).
  , boundMrcOrder :: Percent
  , boundMrcPremiumAtHundred :: Money
  -- ^ The figure of record on the MRC, never overwritten.
  , boundMrcPremiumPlaced :: Money
  -- ^ What was actually placed: the premium as bound.
  , boundMrcBrokerageRate :: Percent
  , boundMrcEarnings :: Money
  -- ^ Brokerage as bound, before any remuneration rule.
  , boundMrcLines :: [BoundLine]
  }
  deriving (Eq, Show)

-- | Freeze a placed MRC as bound. Only lines with a signed share are kept.
-- The premium placed and the brokerage come from "Workbench.Pricing".
boundMrcFrom :: MrcId -> Currency -> Layer -> Percent -> MrcTerms -> [(LineId, Line)] -> BoundMrc
boundMrcFrom mrc currency layer order terms numberedLines =
  let placement = placeMrc terms (map snd numberedLines)
   in BoundMrc
        { boundMrcId = mrc
        , boundMrcCurrency = currency
        , boundMrcLimit = layerLimit layer
        , boundMrcAttachment = layerAttachment layer
        , boundMrcSliceShare = layerSliceShare layer
        , boundMrcOrder = order
        , boundMrcPremiumAtHundred = mrcTermsPremium terms
        , boundMrcPremiumPlaced = mrcPlacementPremiumPlaced placement
        , boundMrcBrokerageRate = mrcTermsBrokerage terms
        , boundMrcEarnings = mrcPlacementBrokerage placement
        , boundMrcLines =
            [ BoundLine lineRef (lineMarket line) (lineRole line) (lineSigned line)
            | (lineRef, line) <- numberedLines
            , lineSigned line > Percent 0
            ]
        }

-- | Where a line stands in force.
data LineStanding
  = LineBound
  | LineCancelled
  -- ^ The line left the MRC. It is kept, not deleted.
  | LineEnded
  -- ^ Replaced by a new line at a different share.
  deriving (Eq, Show)

-- | A line with its history.
data LineInForce = LineInForce
  { lineInForceId :: LineId
  , lineInForceMarket :: Text
  , lineInForceRole :: LineRole
  , lineInForceShare :: Percent
  , lineInForceStanding :: LineStanding
  , lineInForceFrom :: Maybe Day
  -- ^ Nothing for a line that was there at binding.
  , lineInForceTo :: Maybe Day
  }
  deriving (Eq, Show)

-- | One MRC, as bound and in force.
data MrcInForce = MrcInForce
  { inForceMrc :: MrcId
  , inForceCurrency :: Currency
  , inForceLimit :: Money
  -- ^ The layer's whole band.
  , inForceSliceShare :: Percent
  , inForceEffectiveLimit :: Money
  -- ^ What the layer participates in: 'inForceLimit' times 'inForceSliceShare',
  -- to the cent.
  , inForceAttachment :: Money
  , inForceExpiry :: Maybe Day
  -- ^ Set only if an Agreed extension moved it.
  , inForceCancelledFrom :: Maybe Day
  , inForcePremiumAtHundredAsBound :: Money
  -- ^ The MRC's 100% premium as bound, the figure of record.
  , inForcePremiumAsBound :: Money
  , inForceEndorsementPremium :: Money
  -- ^ Additional less return, of the Agreed endorsements.
  , inForcePremium :: Money
  , inForceEarningsAsBound :: Money
  , inForceEarnings :: Money
  -- ^ Before any Fee or Capped Brokerage rule, which applies to the period.
  , inForceLines :: [LineInForce]
  , inForceTotalShare :: Percent
  -- ^ Signed share of the lines still bound.
  , inForceNotFullyPlacedSince :: Maybe Day
  , inForceAgreedCount :: Int
  }
  deriving (Eq, Show)

-- | The lines still bound, by reference. Agreement parties, leaving lines
-- and share changes are chosen from these.
currentLineIds :: MrcInForce -> [LineId]
currentLineIds mrc = [lineInForceId line | line <- inForceLines mrc, lineInForceStanding line == LineBound]

-- | The Agreed endorsements on this MRC, oldest effective date first (ties
-- keep the order they were raised in).
agreedOnMrc :: MrcId -> [Change] -> [(Change, Endorsement)]
agreedOnMrc mrc changes =
  sortOn
    (changeEffective . fst)
    [ (change, endorsement)
    | change <- changes
    , endorsement <- changeEndorsements change
    , endorsementMrc endorsement == mrc
    , endorsementStatus endorsement == Agreed
    ]

-- | One Agreed change of a layer's slice share, for the audit trail.
data SliceShareChange = SliceShareChange
  { sliceChangeEndorsement :: EndorsementId
  , sliceChangeEffective :: Day
  , sliceShareBefore :: Percent
  -- ^ The share in force just before this endorsement.
  , sliceShareAfter :: Percent
  }
  deriving (Eq, Show)

-- | Every Agreed slice-share endorsement on an MRC, oldest effective date
-- first, with the share before and after each. Worked out again each time,
-- so a withdrawn confirmation drops out of it and later "before" figures
-- follow.
sliceShareHistory :: BoundMrc -> [Change] -> [SliceShareChange]
sliceShareHistory bound changes = reverse (snd (foldl step (boundMrcSliceShare bound, []) (agreedOnMrc (boundMrcId bound) changes)))
  where
    step :: (Percent, [SliceShareChange]) -> (Change, Endorsement) -> (Percent, [SliceShareChange])
    step (current, found) (change, endorsement) =
      case endorsementDetail endorsement of
        DetailSliceShare newShare ->
          (newShare, SliceShareChange (endorsementId endorsement) (changeEffective change) current newShare : found)
        _ -> (current, found)

-- | Work out one MRC in force.
mrcInForce :: BoundMrc -> [Change] -> MrcInForce
mrcInForce bound changes = finish (foldl applyOne start (agreedOnMrc (boundMrcId bound) changes))
  where
    start :: MrcInForce
    start =
      MrcInForce
        { inForceMrc = boundMrcId bound
        , inForceCurrency = boundMrcCurrency bound
        , inForceLimit = boundMrcLimit bound
        , inForceSliceShare = boundMrcSliceShare bound
        , inForceEffectiveLimit = participatingLimit (boundMrcLimit bound) (boundMrcSliceShare bound)
        , inForceAttachment = boundMrcAttachment bound
        , inForceExpiry = Nothing
        , inForceCancelledFrom = Nothing
        , inForcePremiumAtHundredAsBound = boundMrcPremiumAtHundred bound
        , inForcePremiumAsBound = boundMrcPremiumPlaced bound
        , inForceEndorsementPremium = zeroMoney
        , inForcePremium = boundMrcPremiumPlaced bound
        , inForceEarningsAsBound = boundMrcEarnings bound
        , inForceEarnings = boundMrcEarnings bound
        , inForceLines = map asBound (boundMrcLines bound)
        , inForceTotalShare = Percent 0
        , inForceNotFullyPlacedSince = Nothing
        , inForceAgreedCount = 0
        }

    asBound :: BoundLine -> LineInForce
    asBound line =
      LineInForce (boundLineId line) (boundLineMarket line) (boundLineRole line) (boundLineShare line) LineBound Nothing Nothing

    -- Premium in force and earnings in force, from the net endorsement premium.
    finish :: MrcInForce -> MrcInForce
    finish working =
      let net = inForceEndorsementPremium working
       in working
            { inForcePremium = addMoney (inForcePremiumAsBound working) net
            , inForceEarnings =
                addMoney
                  (inForceEarningsAsBound working)
                  (roundToCents (moneyTimesPercent net (boundMrcBrokerageRate bound)))
            , inForceTotalShare = sumPercent [lineInForceShare l | l <- inForceLines working, lineInForceStanding l == LineBound]
            , inForceEffectiveLimit = participatingLimit (inForceLimit working) (inForceSliceShare working)
            }

    applyOne :: MrcInForce -> (Change, Endorsement) -> MrcInForce
    applyOne working (change, endorsement) =
      let withPremium = applyPremium endorsement working
          counted = withPremium {inForceAgreedCount = inForceAgreedCount withPremium + 1}
          effective = changeEffective change
       in case (changeType change, endorsementDetail endorsement) of
            (EndorseLimits, DetailLimits newLimit newAttachment) ->
              counted
                { inForceLimit = fromMaybe (inForceLimit counted) newLimit
                , inForceAttachment = fromMaybe (inForceAttachment counted) newAttachment
                }
            (EndorseLimits, DetailSliceShare newShare) -> counted {inForceSliceShare = newShare}
            (EndorseExtension, DetailExtension newExpiry) -> counted {inForceExpiry = Just newExpiry}
            (EndorseCarrier, DetailCarrier carrier) -> applyCarrier effective carrier counted
            (EndorseCancellation, _) ->
              counted
                { inForceCancelledFrom = Just effective
                , inForceLines = map (cancelLine effective) (inForceLines counted)
                , inForceNotFullyPlacedSince = Nothing
                }
            _ -> counted

    applyPremium :: Endorsement -> MrcInForce -> MrcInForce
    applyPremium endorsement working =
      case endorsementPremium endorsement of
        AdditionalPremium amount -> working {inForceEndorsementPremium = addMoney (inForceEndorsementPremium working) amount}
        ReturnPremium amount -> working {inForceEndorsementPremium = subtractMoney (inForceEndorsementPremium working) amount}
        _ -> working

    cancelLine :: Day -> LineInForce -> LineInForce
    cancelLine day line =
      if lineInForceStanding line == LineBound
        then line {lineInForceStanding = LineCancelled, lineInForceTo = Just day}
        else line

    applyCarrier :: Day -> CarrierChange -> MrcInForce -> MrcInForce
    applyCarrier day carrier working =
      let afterLeaving = map (leaveIf day (carrierLeaving carrier)) (inForceLines working)
          afterShares = foldl (changeShare day) afterLeaving (carrierShareChanges carrier)
          afterJoining = afterShares ++ map (joinLine day) (carrierJoining carrier)
          total = sumPercent [lineInForceShare l | l <- afterJoining, lineInForceStanding l == LineBound]
          stillShort = Percent (percentPoints total + 0.0001) < boundMrcOrder bound
          since =
            if stillShort
              then Just (fromMaybe day (inForceNotFullyPlacedSince working))
              else Nothing
       in working {inForceLines = afterJoining, inForceNotFullyPlacedSince = since}

    leaveIf :: Day -> [LineId] -> LineInForce -> LineInForce
    leaveIf day leaving line =
      if lineInForceId line `elem` leaving && lineInForceStanding line == LineBound
        then line {lineInForceStanding = LineCancelled, lineInForceTo = Just day}
        else line

    changeShare :: Day -> [LineInForce] -> ShareChange -> [LineInForce]
    changeShare day existing shareChange =
      let ended = map (endIf day (shareChangeLine shareChange)) existing
          replacement = [newLine | old <- existing, lineInForceId old == shareChangeLine shareChange, lineInForceStanding old == LineBound, let newLine = replaceLine day shareChange old]
       in ended ++ replacement

    endIf :: Day -> LineId -> LineInForce -> LineInForce
    endIf day target line =
      if lineInForceId line == target && lineInForceStanding line == LineBound
        then line {lineInForceStanding = LineEnded, lineInForceTo = Just day}
        else line

    replaceLine :: Day -> ShareChange -> LineInForce -> LineInForce
    replaceLine day shareChange old =
      LineInForce
        (shareChangeNewLineId shareChange)
        (lineInForceMarket old)
        (lineInForceRole old)
        (shareChangeNewShare shareChange)
        LineBound
        (Just day)
        Nothing

    joinLine :: Day -> JoiningLine -> LineInForce
    joinLine day joining =
      LineInForce (joiningLineId joining) (joiningMarket joining) FollowLine (joiningShare joining) LineBound (Just day) Nothing

-- | The lines in force on a given day: started on or before it and not yet
-- ended or cancelled.
linesInForceAt :: Day -> MrcInForce -> [LineInForce]
linesInForceAt day mrc =
  [ line
  | line <- inForceLines mrc
  , maybe True (<= day) (lineInForceFrom line)
  , maybe True (> day) (lineInForceTo line)
  ]

-- | Each insurer's share of an endorsement's premium: its line on the MRC at
-- the effective date, pro rata to the lines then in force. The lines are
-- taken as they stood just before this endorsement's own effects, so a
-- cancellation's return premium goes to the carriers that were on risk, and
-- a leaving carrier takes its part of a return. Earlier Agreed endorsements
-- still count. The split adds up to the typed amount to the cent: any odd
-- cent goes to the largest line. A nil or not-yet-typed premium splits as
-- nothing.
endorsementPremiumSplit :: BoundMrc -> [Change] -> Change -> Endorsement -> [(LineId, Text, Money)]
endorsementPremiumSplit bound changes change endorsement =
  [ (lineInForceId line, lineInForceMarket line, share)
  | (line, share) <- splitMoney amount [(l, lineInForceShare l) | l <- inForceAtDate]
  ]
  where
    inForceAtDate :: [LineInForce]
    inForceAtDate = linesInForceAt (changeEffective change) (mrcInForce bound otherChanges)

    otherChanges :: [Change]
    otherChanges = [other | other <- changes, changeId other /= changeId change]

    amount :: Money
    amount =
      case endorsementPremium endorsement of
        AdditionalPremium typed -> typed
        ReturnPremium typed -> typed
        _ -> zeroMoney

-- ---------------------------------------------------------------------------
-- The whole period

-- | The whole policy period, as bound and in force.
data PeriodView = PeriodView
  { periodViewStatus :: PeriodStatus
  , periodViewExpiry :: Day
  , periodViewMrcs :: [MrcInForce]
  , periodViewPremiumAsBound :: ProgrammeTotal
  , periodViewEndorsementPremium :: ProgrammeTotal
  , periodViewPremium :: ProgrammeTotal
  , periodViewEarningsAsBound :: ProgrammeTotal
  , periodViewEarnings :: ProgrammeTotal
  , periodViewAgreedCount :: Int
  -- ^ For the "changed since bound" marker.
  , periodViewCancellationPartAgreed :: Bool
  }
  deriving (Eq, Show)

-- | Work out the period. Totals are shown only when every MRC is in one
-- currency (nothing is converted). Earnings follow the account's
-- remuneration type.
periodView :: Remuneration -> Day -> Day -> Day -> [BoundMrc] -> [Change] -> PeriodView
periodView remuneration today inception boundExpiry boundMrcs changes =
  PeriodView
    { periodViewStatus = periodStatusOn today inception expiry mrcs
    , periodViewExpiry = expiry
    , periodViewMrcs = mrcs
    , periodViewPremiumAsBound = totalOf inForcePremiumAsBound
    , periodViewEndorsementPremium = totalOf inForceEndorsementPremium
    , periodViewPremium = totalOf inForcePremium
    , periodViewEarningsAsBound = applyRemuneration (totalOf inForceEarningsAsBound)
    , periodViewEarnings = applyRemuneration (totalOf inForceEarnings)
    , periodViewAgreedCount = agreedEndorsementCount changes
    , periodViewCancellationPartAgreed = cancellationPartAgreed changes
    }
  where
    mrcs :: [MrcInForce]
    mrcs = [mrcInForce bound changes | bound <- boundMrcs]

    expiry :: Day
    expiry = expiryInForceOf boundExpiry mrcs

    totalOf :: (MrcInForce -> Money) -> ProgrammeTotal
    totalOf pick = totalInOneCurrency [(inForceCurrency mrc, pick mrc) | mrc <- mrcs]

    applyRemuneration :: ProgrammeTotal -> ProgrammeTotal
    applyRemuneration total =
      case total of
        InOneCurrency currency brokerage -> InOneCurrency currency (earnings remuneration brokerage)
        other -> other

-- | A total, if every amount is in the same currency.
totalInOneCurrency :: [(Currency, Money)] -> ProgrammeTotal
totalInOneCurrency [] = NoLayers
totalInOneCurrency amounts@((first, _) : _) =
  if all (\(currency, _) -> currency == first) amounts
    then InOneCurrency first (sumMoney (map snd amounts))
    else MixedNotConverted

-- | The expiry in force. It moves only when every MRC still in force has an
-- Agreed extension; then it is the earliest of those new expiries.
expiryInForceOf :: Day -> [MrcInForce] -> Day
expiryInForceOf boundExpiry mrcs =
  case [inForceExpiry mrc | mrc <- mrcs, inForceCancelledFrom mrc == Nothing] of
    [] -> boundExpiry
    expiries ->
      case sequence expiries of
        Just days -> minimum days
        Nothing -> boundExpiry

-- | The four statuses of a Bound period: Cancelled when every MRC is
-- cancelled; otherwise Expired after the expiry in force; otherwise Bound,
-- not yet incepted before inception; otherwise In force.
periodStatusOn :: Day -> Day -> Day -> [MrcInForce] -> PeriodStatus
periodStatusOn today inception expiry mrcs
  | not (null mrcs) && all (\mrc -> inForceCancelledFrom mrc /= Nothing) mrcs = PeriodCancelled
  | today > expiry = Expired
  | today < inception = BoundNotYetIncepted
  | otherwise = InForce

-- | The TIV in force after an Agreed schedule change.
data TivInForce = TivInForce
  { tivAmount :: Money
  , tivFrom :: Day
  , tivChange :: ChangeId
  , tivLocationsAdded :: Int
  , tivLocationsRemoved :: Int
  }
  deriving (Eq, Show)

-- | The changes that are fully agreed, oldest effective date first.
agreedChanges :: [Change] -> [Change]
agreedChanges changes = sortOn changeEffective (filter changeIsAgreed changes)

-- | The TIV in force: the latest fully agreed schedule change. The schedule
-- and TIV as bound are kept elsewhere and are not touched. Nothing means no
-- schedule change has been agreed.
tivInForce :: [Change] -> Maybe TivInForce
tivInForce changes =
  case reverse [(change, schedule) | change <- agreedChanges changes, ChangeSchedule schedule <- [changeDetail change]] of
    ((change, schedule) : _) ->
      Just (TivInForce (scheduleTivInForce schedule) (changeEffective change) (changeId change) (scheduleLocationsAdded schedule) (scheduleLocationsRemoved schedule))
    [] -> Nothing

-- | The party details in force: as bound, then each fully agreed parties
-- change in date order (the latest complete record wins). The caller screens
-- again when the result differs from what was screened ("Workbench.Sanctions").
partiesInForce :: ClientParties -> [Change] -> ClientParties
partiesInForce asBound changes =
  foldl (\_ parties -> parties) asBound [parties | change <- agreedChanges changes, ChangeParties parties <- [changeDetail change]]

-- | Is a whole-period cancellation partly agreed (some MRCs, not all)?
cancellationPartAgreed :: [Change] -> Bool
cancellationPartAgreed changes =
  any isPartly changes
  where
    isPartly :: Change -> Bool
    isPartly change =
      changeType change == EndorseCancellation
        && changeCancelLevel change == Just CancelWholePeriod
        && not (changeIsAgreed change)
        && any (\endorsement -> endorsementStatus endorsement == Agreed) (changeEndorsements change)
