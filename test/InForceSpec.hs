{-# LANGUAGE OverloadedStrings #-}

-- | Tests for what is in force on a Bound period: premium, earnings, limits,
-- expiry, carrier lines, cancellation, TIV and parties.
--
-- Every figure here is worked by hand. There is no golden data for
-- endorsements in Appendix B or C of the prototype, so these tests are the
-- only check on the post-bind arithmetic.
--
-- The two MRCs (see "PostBindSupport"):
--   * M01: premium 1,000,000 placed, brokerage 10% (earnings 100,000), two lines 60% / 40%.
--   * M02: premium   500,000 placed, brokerage 20% (earnings 100,000), one line 100%.
module InForceSpec (spec) where

import Data.Time (Day, fromGregorian)
import PostBindSupport
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.PostBind
import Workbench.PostBind.InForce
import Workbench.Pricing
import Workbench.Sanctions

empty :: PostBindRecord
empty = emptyPostBind placement

-- | Raise a change, take every endorsement under it to Agreed, and keep the record.
agreeOn :: ChangeRequest -> [EndorsementEdit] -> PostBindRecord -> PostBindRecord
agreeOn request edits record = snd (raiseAndAgree record request (const edits))

-- | The reference of the first endorsement under a change.
firstEndorsementId :: Change -> EndorsementId
firstEndorsementId change =
  case changeEndorsements change of
    (endorsement : _) -> endorsementId endorsement
    [] -> error "test set-up: the change has no endorsements"

-- | An agreed change with no premium, on one MRC. (A wording change takes a nil premium.)
nilOn :: MrcId -> PostBindRecord -> PostBindRecord
nilOn mrc = agreeOn (wordingRequest [mrc]) [SetPremium NilPremium]

-- | An agreed premium adjustment on one MRC.
premiumOn :: MrcId -> EndorsementPremium -> PostBindRecord -> PostBindRecord
premiumOn mrc premium =
  agreeOn (wordingRequest [mrc]) {requestType = EndorsePremium} [SetPremium premium]

m1 :: PostBindRecord -> MrcInForce
m1 record = mrcInForce bound1 (postBindChanges record)

m2 :: PostBindRecord -> MrcInForce
m2 record = mrcInForce bound2 (postBindChanges record)

view :: Remuneration -> PostBindRecord -> PeriodView
view remuneration record =
  periodView remuneration today inception expiry [bound1, bound2] (postBindChanges record)

usd :: Integer -> ProgrammeTotal
usd amount = InOneCurrency USD (moneyOf amount)

newLine :: LineId
newLine = LineId "SC-000036-P01-M01-L03"

carrierRequest :: ChangeRequest
carrierRequest = (wordingRequest [mrc1]) {requestType = EndorseCarrier, requestEffective = fromGregorian 2026 7 1}

julyFirst :: Day
julyFirst = fromGregorian 2026 7 1

carrierEdits :: CarrierChange -> [EndorsementEdit]
carrierEdits carrier = [SetPremium NilPremium, SetDetail (DetailCarrier carrier)]

withCarrier :: CarrierChange -> PostBindRecord
withCarrier carrier = agreeOn carrierRequest (carrierEdits carrier) empty

spec :: Spec
spec = do
  describe "an MRC as bound, with nothing agreed" $ do
    let mrc = m1 empty

    it "shows premium and earnings as bound, with no endorsement premium" $ do
      inForcePremiumAsBound mrc `shouldBe` moneyOf 1000000
      inForceEndorsementPremium mrc `shouldBe` moneyOf 0
      inForcePremium mrc `shouldBe` moneyOf 1000000
      inForceEarningsAsBound mrc `shouldBe` moneyOf 100000
      inForceEarnings mrc `shouldBe` moneyOf 100000

    it "shows the limit, attachment and lines as bound" $ do
      inForceLimit mrc `shouldBe` moneyOf 25000000
      inForceAttachment mrc `shouldBe` moneyOf 25000000
      inForceExpiry mrc `shouldBe` Nothing
      inForceCancelledFrom mrc `shouldBe` Nothing
      map lineInForceId (inForceLines mrc) `shouldBe` [line1a, line1b]
      inForceTotalShare mrc `shouldBe` Percent 100
      inForceNotFullyPlacedSince mrc `shouldBe` Nothing
      inForceAgreedCount mrc `shouldBe` 0

    it "keeps only lines with a signed share" $ do
      length (boundMrcLines bound1) `shouldBe` 2
      length (boundMrcLines bound2) `shouldBe` 1

  describe "premium in force" $ do
    it "is premium as bound plus additional premiums less return premiums" $ do
      let record =
            premiumOn mrc1 (returned 20000)
              (premiumOn mrc1 (additional 30000) (premiumOn mrc1 (additional 50000) empty))
          mrc = m1 record
      inForceEndorsementPremium mrc `shouldBe` moneyOf 60000
      inForcePremium mrc `shouldBe` moneyOf 1060000
      inForceAgreedCount mrc `shouldBe` 3

    it "never overwrites the premium as bound" $ do
      let mrc = m1 (premiumOn mrc1 (additional 50000) empty)
      inForcePremiumAsBound mrc `shouldBe` moneyOf 1000000
      boundMrcPremiumPlaced bound1 `shouldBe` moneyOf 1000000

    it "can fall below premium as bound when return premiums outweigh additional ones" $ do
      inForcePremium (m1 (premiumOn mrc1 (returned 40000) empty)) `shouldBe` moneyOf 960000

    it "is not moved by a nil premium endorsement" $ do
      let mrc = m1 (nilOn mrc1 empty)
      inForcePremium mrc `shouldBe` moneyOf 1000000
      inForceAgreedCount mrc `shouldBe` 1

    it "moves nothing until the endorsement is Agreed" $ do
      let (change, raised) = raiseOnly empty (wordingRequest [mrc1])
          eid = firstEndorsementId change
          priced = unwrap (editEndorsement grid raiser allLineIds eid (SetPremium (additional 50000)) (unwrap (editEndorsement grid raiser allLineIds eid (SetBasis LeaderOnly) raised)))
          submitted = unwrap (submitEndorsement grid raiser expiry eid priced)
          reviewed = unwrap (reviewEndorsement grid reviewer today eid submitted)
      inForcePremium (m1 priced) `shouldBe` moneyOf 1000000
      inForcePremium (m1 submitted) `shouldBe` moneyOf 1000000
      inForcePremium (m1 reviewed) `shouldBe` moneyOf 1000000

    it "leaves the other MRC alone" $ do
      let record = premiumOn mrc1 (additional 50000) empty
      inForcePremium (m2 record) `shouldBe` moneyOf 500000

    it "goes back by itself when a confirmation is withdrawn" $ do
      let (change, record) = raiseAndAgree empty (wordingRequest [mrc1]) (const [SetPremium (additional 50000)])
          eid = firstEndorsementId change
          reverted = unwrap (unconfirmEndorsement grid confirmer eid record)
      inForcePremium (m1 record) `shouldBe` moneyOf 1050000
      inForcePremium (m1 reverted) `shouldBe` moneyOf 1000000
      inForceEarnings (m1 reverted) `shouldBe` moneyOf 100000

    it "is not moved by a declined endorsement" $ do
      let (change, raised) = raiseOnly empty (wordingRequest [mrc1])
          eid = firstEndorsementId change
          set e r = unwrap (editEndorsement grid raiser allLineIds eid e r)
          priced = set (SetPremium (additional 50000)) (set (SetBasis LeaderOnly) raised)
          submitted = unwrap (submitEndorsement grid raiser expiry eid priced)
          reviewed = unwrap (reviewEndorsement grid reviewer today eid submitted)
          declined = unwrap (declineEndorsement grid confirmer today "Leader refused" eid reviewed)
      inForcePremium (m1 declined) `shouldBe` moneyOf 1000000

  describe "earnings in force" $ do
    it "moves by the net endorsement premium at the MRC's own brokerage rate" $ do
      let record = premiumOn mrc1 (additional 50000) empty
      inForceEarnings (m1 record) `shouldBe` moneyOf 105000
      inForceEarningsAsBound (m1 record) `shouldBe` moneyOf 100000

    it "uses the rate of each MRC: 10% on M01 and 20% on M02" $ do
      let record = premiumOn mrc2 (additional 10000) (premiumOn mrc1 (additional 10000) empty)
      inForceEarnings (m1 record) `shouldBe` moneyOf 101000
      inForceEarnings (m2 record) `shouldBe` moneyOf 102000

    it "falls on a return premium" $ do
      inForceEarnings (m1 (premiumOn mrc1 (returned 40000) empty)) `shouldBe` moneyOf 96000

    it "rounds the net endorsement premium once, not each endorsement" $ do
      -- 333.33 at 10% is 33.333 each. Rounding each gives 66.66; the net 666.66 at 10% is 66.666, rounded once: 66.67.
      let record =
            premiumOn mrc1 (unwrap (additionalPremium (Money 333.33)))
              (premiumOn mrc1 (unwrap (additionalPremium (Money 333.33))) empty)
      inForceEarnings (m1 record) `shouldBe` Money 100066.67

    it "has no brokerage field on an endorsement: the rate is the MRC's" $ do
      let record = premiumOn mrc1 (additional 50000) empty
      boundMrcBrokerageRate bound1 `shouldBe` Percent 10
      inForceEarnings (m1 record) `shouldBe` addMoney (boundMrcEarnings bound1) (Money 5000)

  describe "the period, by remuneration type" $ do
    let record = premiumOn mrc1 (additional 60000) empty

    it "shows brokerage totals as bound and in force" $ do
      let asBoundView = view RemunerationBrokerage empty
          inForceView = view RemunerationBrokerage record
      periodViewPremiumAsBound asBoundView `shouldBe` usd 1500000
      periodViewPremium asBoundView `shouldBe` usd 1500000
      periodViewEarningsAsBound asBoundView `shouldBe` usd 200000
      periodViewEarnings asBoundView `shouldBe` usd 200000
      periodViewEndorsementPremium inForceView `shouldBe` usd 60000
      periodViewPremium inForceView `shouldBe` usd 1560000
      periodViewEarnings inForceView `shouldBe` usd 206000
      periodViewEarningsAsBound inForceView `shouldBe` usd 200000

    it "on a Fee account, endorsement premium moves no earnings" $ do
      let fee = RemunerationFee (moneyOf 25000)
      periodViewEarnings (view fee empty) `shouldBe` usd 25000
      periodViewEarnings (view fee record) `shouldBe` usd 25000
      periodViewPremium (view fee record) `shouldBe` usd 1560000

    it "on Capped Brokerage, the cap applies to the total" $ do
      let capped limit = RemunerationCapped (moneyOf limit)
      periodViewEarnings (view (capped 150000) empty) `shouldBe` usd 150000
      periodViewEarnings (view (capped 150000) record) `shouldBe` usd 150000
      periodViewEarnings (view (capped 205000) empty) `shouldBe` usd 200000
      periodViewEarnings (view (capped 205000) record) `shouldBe` usd 205000

    it "shows no single total when the MRCs are in different currencies" $ do
      let mixed = periodView RemunerationBrokerage today inception expiry [bound1, bound2InCad] []
      periodViewPremium mixed `shouldBe` MixedNotConverted
      periodViewEarnings mixed `shouldBe` MixedNotConverted
      map inForcePremium (periodViewMrcs mixed) `shouldBe` [moneyOf 1000000, moneyOf 500000]
      map inForceCurrency (periodViewMrcs mixed) `shouldBe` [USD, CAD]

    it "shows no total for a period with no MRCs" $ do
      periodViewPremium (periodView RemunerationBrokerage today inception expiry [] []) `shouldBe` NoLayers

    it "counts agreed endorsements for the 'changed since bound' marker" $ do
      periodViewAgreedCount (view RemunerationBrokerage empty) `shouldBe` 0
      periodViewAgreedCount (view RemunerationBrokerage record) `shouldBe` 1

  describe "limit, attachment and expiry" $ do
    it "follows an Agreed change of limit and keeps the attachment" $ do
      let record = agreeOn (wordingRequest [mrc1]) {requestType = EndorseLimits} [SetPremium NilPremium, SetDetail (DetailLimits (Just (moneyOf 30000000)) Nothing)] empty
      inForceLimit (m1 record) `shouldBe` moneyOf 30000000
      inForceAttachment (m1 record) `shouldBe` moneyOf 25000000
      boundMrcLimit bound1 `shouldBe` moneyOf 25000000

    it "follows an Agreed change of attachment and keeps the limit" $ do
      let record = agreeOn (wordingRequest [mrc1]) {requestType = EndorseLimits} [SetPremium NilPremium, SetDetail (DetailLimits Nothing (Just (moneyOf 20000000)))] empty
      inForceAttachment (m1 record) `shouldBe` moneyOf 20000000
      inForceLimit (m1 record) `shouldBe` moneyOf 25000000

    it "does not move the period expiry until every MRC is extended" $ do
      let newExpiry = fromGregorian 2027 3 31
          extend mrcs = agreeOn (wordingRequest mrcs) {requestType = EndorseExtension} [SetPremium NilPremium, SetDetail (DetailExtension newExpiry)]
          one = extend [mrc1] empty
          both = extend [mrc1, mrc2] empty
      inForceExpiry (m1 one) `shouldBe` Just newExpiry
      periodViewExpiry (view RemunerationBrokerage one) `shouldBe` expiry
      periodViewExpiry (view RemunerationBrokerage both) `shouldBe` newExpiry

    it "takes the earliest new expiry when MRCs are extended to different dates" $ do
      let early = fromGregorian 2027 1 31
          late = fromGregorian 2027 6 30
          extendTo mrc day = agreeOn (wordingRequest [mrc]) {requestType = EndorseExtension} [SetPremium NilPremium, SetDetail (DetailExtension day)]
          record = extendTo mrc2 late (extendTo mrc1 early empty)
      periodViewExpiry (view RemunerationBrokerage record) `shouldBe` early

  describe "carrier changes" $ do
    it "marks a leaving line Cancelled, keeps it, and flags the MRC as not fully placed since" $ do
      let mrc = m1 (withCarrier noCarrierChange {carrierLeaving = [line1b]})
          leaving = [l | l <- inForceLines mrc, lineInForceId l == line1b]
      map lineInForceStanding leaving `shouldBe` [LineCancelled]
      map lineInForceTo leaving `shouldBe` [Just julyFirst]
      inForceTotalShare mrc `shouldBe` Percent 60
      inForceNotFullyPlacedSince mrc `shouldBe` Just julyFirst
      currentLineIds mrc `shouldBe` [line1a]

    it "does not block a short-of-order MRC" $ do
      -- The agreement went through above: a short line is flagged, never refused.
      inForceAgreedCount (m1 (withCarrier noCarrierChange {carrierLeaving = [line1b]})) `shouldBe` 1

    it "does not flag the MRC when a replacement carrier brings it back to order" $ do
      let record = withCarrier noCarrierChange {carrierLeaving = [line1b], carrierJoining = [JoiningLine "New Co" (Percent 40) newLine]}
          mrc = m1 record
      inForceTotalShare mrc `shouldBe` Percent 100
      inForceNotFullyPlacedSince mrc `shouldBe` Nothing
      currentLineIds mrc `shouldBe` [line1a, newLine]

    it "gives a joining line a new reference and a follow role" $ do
      let mrc = m1 (withCarrier noCarrierChange {carrierJoining = [JoiningLine "New Co" (Percent 10) newLine]})
          joined = [l | l <- inForceLines mrc, lineInForceId l == newLine]
      map lineInForceMarket joined `shouldBe` ["New Co"]
      map lineInForceRole joined `shouldBe` [FollowLine]
      map lineInForceFrom joined `shouldBe` [Just julyFirst]

    it "ends the old line and starts a new one on a change of share" $ do
      let mrc = m1 (withCarrier noCarrierChange {carrierShareChanges = [ShareChange line1b (Percent 30) newLine]})
          byId wanted = [l | l <- inForceLines mrc, lineInForceId l == wanted]
      map lineInForceStanding (byId line1b) `shouldBe` [LineEnded]
      map lineInForceShare (byId newLine) `shouldBe` [Percent 30]
      map lineInForceMarket (byId newLine) `shouldBe` ["Follow Co"]
      inForceTotalShare mrc `shouldBe` Percent 90
      inForceNotFullyPlacedSince mrc `shouldBe` Just julyFirst

    it "reads the lines in force on a given day" $ do
      let mrc = m1 (withCarrier noCarrierChange {carrierLeaving = [line1b]})
          ids day = map lineInForceId (linesInForceAt day mrc)
      ids (fromGregorian 2026 6 30) `shouldBe` [line1a, line1b]
      ids julyFirst `shouldBe` [line1a]

    it "keeps the earliest 'not fully placed since' date across several carrier changes" $ do
      let later = (wordingRequest [mrc1]) {requestType = EndorseCarrier, requestEffective = fromGregorian 2026 9 1}
          record =
            agreeOn later (carrierEdits noCarrierChange {carrierShareChanges = [ShareChange line1a (Percent 50) (LineId "SC-000036-P01-M01-L04")]})
              (withCarrier noCarrierChange {carrierLeaving = [line1b]})
      inForceNotFullyPlacedSince (m1 record) `shouldBe` Just julyFirst

  describe "splitting an endorsement premium between insurers" $ do
    let splitFor record =
          case postBindChanges record of
            [change] -> case changeEndorsements change of
              (endorsement : _) -> endorsementPremiumSplit bound1 (postBindChanges record) change endorsement
              [] -> []
            _ -> []
        amounts record = [amount | (_, _, amount) <- splitFor record]

    it "is pro rata to the lines in force" $ do
      amounts (premiumOn mrc1 (additional 60000) empty) `shouldBe` [moneyOf 36000, moneyOf 24000]

    it "names each insurer's line and market" $ do
      [(l, market) | (l, market, _) <- splitFor (premiumOn mrc1 (additional 60000) empty)]
        `shouldBe` [(line1a, "Lead Syndicate"), (line1b, "Follow Co")]

    it "adds up to the typed amount to the cent, the odd cent going to the largest line" $ do
      let record = premiumOn mrc1 (unwrap (additionalPremium (Money 100.01))) empty
      amounts record `shouldBe` [Money 60.01, Money 40.00]
      sumMoney (amounts record) `shouldBe` Money 100.01
      amounts (premiumOn mrc1 (unwrap (additionalPremium (Money 0.01))) empty) `shouldBe` [Money 0.01, Money 0]

    it "splits a return premium the same way" $ do
      amounts (premiumOn mrc1 (returned 10000) empty) `shouldBe` [moneyOf 6000, moneyOf 4000]

    it "splits nothing for a nil premium" $ do
      amounts (nilOn mrc1 empty) `shouldBe` [moneyOf 0, moneyOf 0]

    it "gives a cancellation's return premium to the carriers that were on risk" $ do
      -- Every line ends on the cancellation date. The return still goes to them,
      -- not to nobody.
      let record = agreeOn (cancellationRequest CancelOneMrc [mrc1]) [SetPremium (returned 10000)] empty
      amounts record `shouldBe` [moneyOf 6000, moneyOf 4000]

    it "gives a leaving carrier's return premium to the lines on risk before it left" $ do
      let record = agreeOn carrierRequest (SetPremium (returned 10000) : [SetDetail (DetailCarrier noCarrierChange {carrierLeaving = [line1b]})]) empty
      amounts record `shouldBe` [moneyOf 6000, moneyOf 4000]

  describe "cancellation" $ do
    it "cancels one MRC from its effective date and keeps the lines, marked Cancelled" $ do
      let record = agreeOn (cancellationRequest CancelOneMrc [mrc2]) [SetPremium (returned 25000)] empty
          mrc = m2 record
      inForceCancelledFrom mrc `shouldBe` Just (fromGregorian 2026 8 1)
      map lineInForceStanding (inForceLines mrc) `shouldBe` [LineCancelled]
      inForcePremium mrc `shouldBe` moneyOf 475000
      inForceNotFullyPlacedSince mrc `shouldBe` Nothing

    it "leaves the period In force when only one MRC is cancelled" $ do
      let record = agreeOn (cancellationRequest CancelOneMrc [mrc2]) [SetPremium NilPremium] empty
      periodViewStatus (view RemunerationBrokerage record) `shouldBe` InForce
      inForceCancelledFrom (m1 record) `shouldBe` Nothing

    it "makes the period Cancelled when every MRC is cancelled" $ do
      let record = agreeOn (cancellationRequest CancelWholePeriod []) [SetPremium NilPremium] empty
      periodViewStatus (view RemunerationBrokerage record) `shouldBe` PeriodCancelled
      map inForceCancelledFrom (periodViewMrcs (view RemunerationBrokerage record))
        `shouldBe` [Just (fromGregorian 2026 8 1), Just (fromGregorian 2026 8 1)]

    it "is not Cancelled while a whole-period cancellation is only part agreed" $ do
      let (change, raised) = raiseOnly empty (cancellationRequest CancelWholePeriod [])
          firstId = firstEndorsementId change
          part = agreeEndorsement [SetPremium NilPremium] firstId raised
      periodViewStatus (view RemunerationBrokerage part) `shouldBe` InForce
      periodViewCancellationPartAgreed (view RemunerationBrokerage part) `shouldBe` True
      cancellationPartAgreed (postBindChanges empty) `shouldBe` False
      cancellationPartAgreed (postBindChanges (nilOn mrc1 empty)) `shouldBe` False

    it "reverts when a cancellation confirmation is withdrawn" $ do
      let (change, record) = raiseAndAgree empty (cancellationRequest CancelOneMrc [mrc1]) (const [SetPremium NilPremium])
          eid = firstEndorsementId change
          reverted = unwrap (unconfirmEndorsement grid confirmer eid record)
      inForceCancelledFrom (m1 record) `shouldBe` Just (fromGregorian 2026 8 1)
      inForceCancelledFrom (m1 reverted) `shouldBe` Nothing

  describe "the status of the period" $ do
    let status day mrcs = periodStatusOn day inception expiry (map (\b -> mrcInForce b []) mrcs)

    it "is Bound not yet incepted before inception" $ do
      status (fromGregorian 2025 12 31) [bound1] `shouldBe` BoundNotYetIncepted

    it "is In force from inception to expiry, both days included" $ do
      status inception [bound1] `shouldBe` InForce
      status today [bound1] `shouldBe` InForce
      status expiry [bound1] `shouldBe` InForce

    it "is Expired the day after expiry" $ do
      status (fromGregorian 2027 1 1) [bound1] `shouldBe` Expired

    it "is not Cancelled with no MRCs at all" $ do
      status today [] `shouldBe` InForce

  describe "TIV in force" $ do
    let scheduleRequest = (wordingRequest [mrc1, mrc2]) {requestType = EndorseSchedule, requestDetail = ChangeSchedule (ScheduleChange (moneyOf 90000000) 2 1)}

    it "is nothing until a schedule change is Agreed" $ do
      tivInForce (postBindChanges empty) `shouldBe` Nothing
      tivInForce (postBindChanges (snd (raiseOnly empty scheduleRequest))) `shouldBe` Nothing

    it "changes only once every endorsement under the change is Agreed" $ do
      let (change, raised) = raiseOnly empty scheduleRequest
          firstId = firstEndorsementId change
          part = agreeEndorsement [SetPremium NilPremium] firstId raised
      tivInForce (postBindChanges part) `shouldBe` Nothing
      let (_, full) = raiseAndAgree empty scheduleRequest (const [SetPremium NilPremium])
      fmap tivAmount (tivInForce (postBindChanges full)) `shouldBe` Just (moneyOf 90000000)
      fmap tivFrom (tivInForce (postBindChanges full)) `shouldBe` Just (fromGregorian 2026 5 1)
      fmap tivLocationsAdded (tivInForce (postBindChanges full)) `shouldBe` Just 2
      fmap tivLocationsRemoved (tivInForce (postBindChanges full)) `shouldBe` Just 1

    it "takes the latest agreed schedule change" $ do
      let first = snd (raiseAndAgree empty scheduleRequest (const [SetPremium NilPremium]))
          later = scheduleRequest {requestEffective = fromGregorian 2026 7 1, requestDetail = ChangeSchedule (ScheduleChange (moneyOf 95000000) 1 0)}
          second = snd (raiseAndAgree first later (const [SetPremium NilPremium]))
      fmap tivAmount (tivInForce (postBindChanges second)) `shouldBe` Just (moneyOf 95000000)

  describe "parties in force" $ do
    let named name = Party name "1 Main Street" "Toronto" "Canada"
        asBound = ClientParties True (named "") (named "Original Insured Ltd")
        newParties = ClientParties True (named "") (named "Renamed Insured Inc")
        partiesRequest = (wordingRequest [mrc1, mrc2]) {requestType = EndorseParties, requestDetail = ChangeParties newParties}

    it "are as bound until a parties change is fully Agreed" $ do
      partiesInForce asBound (postBindChanges (snd (raiseOnly empty partiesRequest))) `shouldBe` asBound

    it "follow an Agreed parties change, leaving the bound record untouched" $ do
      let record = snd (raiseAndAgree empty partiesRequest (const [SetPremium NilPremium]))
      partiesInForce asBound (postBindChanges record) `shouldBe` newParties
      asBound `shouldBe` ClientParties True (named "") (named "Original Insured Ltd")
