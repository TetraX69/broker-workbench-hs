{-# LANGUAGE OverloadedStrings #-}

-- | Tests for raising changes and the life of an endorsement.
module PostBindSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (fromGregorian)
import PostBindSupport
import Test.Hspec
import TestHelpers (testUser, unwrap)
import Workbench.Gates
import Workbench.Identifiers
import Workbench.Money
import Workbench.Permissions
import Workbench.PostBind
import Workbench.Sanctions

empty :: PostBindRecord
empty = emptyPostBind placement

endorsementIdsOf :: Change -> [EndorsementId]
endorsementIdsOf = map endorsementId . changeEndorsements

statusOfEndorsement :: EndorsementId -> PostBindRecord -> Maybe EndorsementStatus
statusOfEndorsement wanted record = fmap (endorsementStatus . snd) (findEndorsement wanted record)

-- | A record with a wording change on MRC 1 still at Draft.
draftRecord :: (EndorsementId, PostBindRecord)
draftRecord =
  let (change, record) = raiseOnly empty (wordingRequest [mrc1])
   in (head' (endorsementIdsOf change), record)

head' :: [EndorsementId] -> EndorsementId
head' ids = case ids of
  (first : _) -> first
  [] -> error "test set-up: no endorsement raised"

-- | Premium typed and ready to submit.
readyEdits :: [EndorsementEdit]
readyEdits = [SetBasis LeaderOnly, SetPremium NilPremium]

-- | The draft, with its basis and premium set.
filledDraft :: (EndorsementId, PostBindRecord)
filledDraft =
  let (eid, record) = draftRecord
   in (eid, foldl (\current edit -> unwrap (editEndorsement grid raiser allLineIds eid edit current)) record readyEdits)

-- | The draft, submitted and reviewed: out for agreement.
reviewedRecord :: (EndorsementId, PostBindRecord)
reviewedRecord =
  let (eid, record) = filledDraft
      submitted = unwrap (submitEndorsement grid raiser expiry eid record)
   in (eid, unwrap (reviewEndorsement grid reviewer today eid submitted))

spec :: Spec
spec = do
  describe "raising a change" $ do
    it "creates one Draft endorsement for each MRC ticked, with its own reference" $ do
      let (change, _) = raiseOnly empty (wordingRequest [mrc1, mrc2])
      changeId change `shouldBe` ChangeId "SC-000036-P01-C01"
      endorsementIdsOf change
        `shouldBe` [EndorsementId "SC-000036-P01-M01-E01", EndorsementId "SC-000036-P01-M02-E01"]
      map endorsementStatus (changeEndorsements change) `shouldBe` [Draft, Draft]
      changeRaisedBy change `shouldBe` userId raiser

    it "starts each endorsement with no premium typed: nothing is suggested" $ do
      let (change, _) = raiseOnly empty (wordingRequest [mrc1])
      map endorsementPremium (changeEndorsements change) `shouldBe` [NoPremiumYet]

    it "never reuses a number, even when an endorsement is withdrawn" $ do
      let (first, record) = raiseOnly empty (wordingRequest [mrc1])
          withdrawn = unwrap (withdrawEndorsement grid raiser today "Raised in error" (head' (endorsementIdsOf first)) record)
          (second, _) = raiseOnly withdrawn (wordingRequest [mrc1])
      changeId second `shouldBe` ChangeId "SC-000036-P01-C02"
      endorsementIdsOf second `shouldBe` [EndorsementId "SC-000036-P01-M01-E02"]

    it "needs the Raise an endorsement permission" $ do
      raiseAs readOnlyUser empty (wordingRequest [mrc1]) `shouldSatisfy` isLeftWith (Refused (NotPermitted RaiseEndorsement ReadOnly))

    it "is refused before the period is Bound" $ do
      raiseChange grid raiser raiseContext {raisePeriodStatus = Nothing} (wordingRequest [mrc1]) empty
        `shouldSatisfy` isLeftWith PeriodNotBound

    it "is refused on a Cancelled or Expired period" $ do
      raiseChange grid raiser raiseContext {raisePeriodStatus = Just PeriodCancelled} (wordingRequest [mrc1]) empty
        `shouldSatisfy` isLeftWith (PeriodTakesNoEndorsement PeriodCancelled)
      raiseChange grid raiser raiseContext {raisePeriodStatus = Just Expired} (wordingRequest [mrc1]) empty
        `shouldSatisfy` isLeftWith (PeriodTakesNoEndorsement Expired)

    it "is allowed on a period that is Bound but not yet incepted" $ do
      raiseChange grid raiser raiseContext {raisePeriodStatus = Just BoundNotYetIncepted} (wordingRequest [mrc1]) empty
        `shouldSatisfy` isRight'

    it "needs a description and a reason" $ do
      raiseAs raiser empty (wordingRequest [mrc1]) {requestDescription = "  "} `shouldSatisfy` isLeftWith DescriptionRequired
      raiseAs raiser empty (wordingRequest [mrc1]) {requestReason = ""} `shouldSatisfy` isLeftWith ReasonMissing

    it "keeps the effective date between inception and the expiry in force" $ do
      raiseAs raiser empty (wordingRequest [mrc1]) {requestEffective = fromGregorian 2025 12 1}
        `shouldSatisfy` isLeftWith (EffectiveBeforeInception inception)
      raiseAs raiser empty (wordingRequest [mrc1]) {requestEffective = fromGregorian 2027 6 1}
        `shouldSatisfy` isLeftWith (EffectiveAfterExpiry expiry)

    it "needs at least one MRC, and only bound MRCs of this period" $ do
      raiseAs raiser empty (wordingRequest []) `shouldSatisfy` isLeftWith NoMrcTicked
      raiseAs raiser empty (wordingRequest [mrc3]) `shouldSatisfy` isLeftWith (UnknownMrc mrc3)

    it "accepts the firm's own type, and refuses one it does not have" $ do
      raiseAs raiser empty (wordingRequest [mrc1]) {requestType = EndorseFirmType "Loss payee notation"} `shouldSatisfy` isRight'
      raiseAs raiser empty (wordingRequest [mrc1]) {requestType = EndorseFirmType "Made up"}
        `shouldSatisfy` isLeftWith (UnknownEndorsementType "Made up")

    it "refuses detail that does not belong to the type" $ do
      raiseAs raiser empty (wordingRequest [mrc1]) {requestType = EndorseSchedule}
        `shouldSatisfy` isLeftWith DetailDoesNotMatchType
      raiseAs raiser empty (wordingRequest [mrc1]) {requestDetail = ChangeSchedule (ScheduleChange (moneyOf 1) 0 0)}
        `shouldSatisfy` isLeftWith DetailDoesNotMatchType

    it "refuses a schedule change with a negative TIV" $ do
      raiseAs raiser empty (wordingRequest [mrc1]) {requestType = EndorseSchedule, requestDetail = ChangeSchedule (ScheduleChange (moneyOf (-1)) 0 0)}
        `shouldSatisfy` isLeftWith TivCannotBeNegative

    it "refuses incomplete new party details" $ do
      let blank = Party "" "" "" ""
          parties = ClientParties True blank blank
      raiseAs raiser empty (wordingRequest [mrc1]) {requestType = EndorseParties, requestDetail = ChangeParties parties}
        `shouldSatisfy` isLeftWith (PartiesIncomplete [InsuredNameMissing, InsuredStreetMissing, InsuredCountryMissing])

    it "takes every MRC still in force for a whole-period cancellation" $ do
      let (change, _) = raiseOnly empty (cancellationRequest CancelWholePeriod [])
      map endorsementMrc (changeEndorsements change) `shouldBe` [mrc1, mrc2]
      changeCancelLevel change `shouldBe` Just CancelWholePeriod

    it "cancels only the ticked MRC at MRC level" $ do
      let (change, _) = raiseOnly empty (cancellationRequest CancelOneMrc [mrc2])
      map endorsementMrc (changeEndorsements change) `shouldBe` [mrc2]
      changeCancelLevel change `shouldBe` Just CancelOneMrc

    it "records no cancellation level on other types" $ do
      let (change, _) = raiseOnly empty (wordingRequest [mrc1])
      changeCancelLevel change `shouldBe` Nothing

  describe "editing an endorsement" $ do
    let (eid, record) = draftRecord

    it "needs the Raise an endorsement permission" $ do
      editEndorsement grid readOnlyUser allLineIds eid (SetBasis LeaderOnly) record
        `shouldSatisfy` isLeftWith (Refused (NotPermitted RaiseEndorsement ReadOnly))

    it "records the agreement basis, and clears parties when the basis is not 'leader and parties'" $ do
      let withParty = unwrap (editEndorsement grid raiser allLineIds eid (TickAgreementParty line1b True) (unwrap (editEndorsement grid raiser allLineIds eid (SetBasis LeaderAndParties) record)))
          cleared = unwrap (editEndorsement grid raiser allLineIds eid (SetBasis EveryParticipant) withParty)
      fmap (endorsementAgreementParties . snd) (findEndorsement eid withParty) `shouldBe` Just [line1b]
      fmap (endorsementAgreementParties . snd) (findEndorsement eid cleared) `shouldBe` Just []

    it "ticks agreement parties from the MRC's lines in force only" $ do
      editEndorsement grid raiser allLineIds eid (TickAgreementParty (LineId "SC-000036-P01-M01-L99") True) record
        `shouldSatisfy` isLeftWith (NotASignedLine (LineId "SC-000036-P01-M01-L99"))

    it "refuses an additional premium on a cancellation" $ do
      let (change, cancelRecord) = raiseOnly empty (cancellationRequest CancelOneMrc [mrc1])
          cid = head' (endorsementIdsOf change)
      editEndorsement grid raiser allLineIds cid (SetPremium (additional 100)) cancelRecord
        `shouldSatisfy` isLeftWith CancellationCannotBeAdditional
      editEndorsement grid raiser allLineIds cid (SetPremium (returned 100)) cancelRecord `shouldSatisfy` isRight'

    it "refuses a premium of nil or less typed as additional or return" $ do
      additionalPremium (moneyOf 0) `shouldBe` Left PremiumAmountMustBePositive
      returnPremium (moneyOf (-5)) `shouldBe` Left PremiumAmountMustBePositive

    it "rounds a typed premium to the cent" $ do
      additionalPremium (Money 100.005) `shouldBe` Right (AdditionalPremium (Money 100.01))

    it "refuses detail that does not belong to the type" $ do
      editEndorsement grid raiser allLineIds eid (SetDetail (DetailExtension expiry)) record
        `shouldSatisfy` isLeftWith DetailDoesNotMatchType

    it "refuses a carrier change on a line that is not in force, or a bad share, or a line twice" $ do
      let (change, carrierRecord) = raiseOnly empty (wordingRequest [mrc1]) {requestType = EndorseCarrier}
          cid = head' (endorsementIdsOf change)
          carrier c = editEndorsement grid raiser allLineIds cid (SetDetail (DetailCarrier c)) carrierRecord
          ghost = LineId "SC-000036-P01-M01-L77"
      carrier noCarrierChange {carrierLeaving = [ghost]} `shouldSatisfy` isLeftWith (NotASignedLine ghost)
      carrier noCarrierChange {carrierJoining = [JoiningLine "New Co" (Percent 0) (LineId "SC-000036-P01-M01-L03")]}
        `shouldSatisfy` isLeftWith (ShareMustBeAboveNilUpTo100 (Percent 0))
      carrier noCarrierChange {carrierJoining = [JoiningLine " " (Percent 20) (LineId "SC-000036-P01-M01-L03")]}
        `shouldSatisfy` isLeftWith JoiningMarketMissing
      carrier noCarrierChange {carrierLeaving = [line1b], carrierShareChanges = [ShareChange line1b (Percent 10) (LineId "SC-000036-P01-M01-L03")]}
        `shouldSatisfy` isLeftWith (LineChangedTwice line1b)

    it "refuses a new limit of nil and a negative attachment" $ do
      let (change, limitRecord) = raiseOnly empty (wordingRequest [mrc1]) {requestType = EndorseLimits}
          cid = head' (endorsementIdsOf change)
          edit detail = editEndorsement grid raiser allLineIds cid (SetDetail detail) limitRecord
      edit (DetailLimits (Just (moneyOf 0)) Nothing) `shouldSatisfy` isLeftWith NewLimitMustBePositive
      edit (DetailLimits Nothing (Just (moneyOf (-1)))) `shouldSatisfy` isLeftWith NewAttachmentCannotBeNegative

    it "clears the peer review when an endorsement is edited after review" $ do
      let (reviewedId, reviewed) = reviewedRecord
          edited = unwrap (editEndorsement grid raiser allLineIds reviewedId (SetPremium (additional 500)) reviewed)
      statusOfEndorsement reviewedId reviewed `shouldBe` Just AwaitingAgreement
      statusOfEndorsement reviewedId edited `shouldBe` Just AwaitingPeerReview
      fmap (endorsementReview . snd) (findEndorsement reviewedId edited) `shouldBe` Just Nothing

    it "keeps the peer review when an edit changes nothing" $ do
      let (reviewedId, reviewed) = reviewedRecord
          same = unwrap (editEndorsement grid raiser allLineIds reviewedId (SetPremium NilPremium) reviewed)
      statusOfEndorsement reviewedId same `shouldBe` Just AwaitingAgreement

    it "cannot be edited once Agreed, Declined or Withdrawn" $ do
      let (change, raised) = raiseOnly empty (wordingRequest [mrc1])
          cid = head' (endorsementIdsOf change)
          agreedRecord = agreeEndorsement [SetPremium NilPremium] cid raised
      editEndorsement grid raiser allLineIds cid (SetPremium NilPremium) agreedRecord
        `shouldSatisfy` isLeftWith (EndorsementIsNotOpen Agreed)

    it "reports an endorsement that does not exist" $ do
      let ghost = EndorsementId "SC-000036-P01-M01-E99"
      editEndorsement grid raiser allLineIds ghost (SetBasis LeaderOnly) record `shouldSatisfy` isLeftWith (EndorsementNotFound ghost)

  describe "submitting for peer review" $ do
    let (eid, record) = draftRecord

    it "says what is still needed" $ do
      submitEndorsement grid raiser expiry eid record
        `shouldSatisfy` isLeftWith (StillNeeded [MissingAgreementBasis, MissingPremiumChoice])

    it "needs at least one agreement party for 'leader and parties'" $ do
      let basis = unwrap (editEndorsement grid raiser allLineIds eid (SetBasis LeaderAndParties) record)
          priced = unwrap (editEndorsement grid raiser allLineIds eid (SetPremium NilPremium) basis)
      submitEndorsement grid raiser expiry eid priced `shouldSatisfy` isLeftWith (StillNeeded [MissingAgreementParty])

    it "moves a complete Draft to Awaiting peer review" $ do
      let (filledId, filled) = filledDraft
      statusOfEndorsement filledId (unwrap (submitEndorsement grid raiser expiry filledId filled)) `shouldBe` Just AwaitingPeerReview

    it "is only for a Draft" $ do
      let (filledId, filled) = filledDraft
          submitted = unwrap (submitEndorsement grid raiser expiry filledId filled)
      submitEndorsement grid raiser expiry filledId submitted `shouldSatisfy` isLeftWith (NotInStatus AwaitingPeerReview)

    it "asks for what each type needs" $ do
      let (change, raised) = raiseOnly empty (wordingRequest [mrc1]) {requestType = EndorseExtension}
          cid = head' (endorsementIdsOf change)
          based = foldl (\r e -> unwrap (editEndorsement grid raiser allLineIds cid e r)) raised readyEdits
      submitEndorsement grid raiser expiry cid based `shouldSatisfy` isLeftWith (StillNeeded [MissingNewExpiry])
      let early = unwrap (editEndorsement grid raiser allLineIds cid (SetDetail (DetailExtension expiry)) based)
      submitEndorsement grid raiser expiry cid early `shouldSatisfy` isLeftWith (StillNeeded [NewExpiryNotLater expiry])
      let later = unwrap (editEndorsement grid raiser allLineIds cid (SetDetail (DetailExtension (fromGregorian 2027 3 31))) based)
      submitEndorsement grid raiser expiry cid later `shouldSatisfy` isRight'

    it "does not accept a premium adjustment of nil" $ do
      let (change, raised) = raiseOnly empty (wordingRequest [mrc1]) {requestType = EndorsePremium}
          cid = head' (endorsementIdsOf change)
          based = foldl (\r e -> unwrap (editEndorsement grid raiser allLineIds cid e r)) raised readyEdits
      submitEndorsement grid raiser expiry cid based `shouldSatisfy` isLeftWith (StillNeeded [MissingPremiumAdjustment])

  describe "peer review of an endorsement" $ do
    let (eid, record) = filledDraft
        submitted = unwrap (submitEndorsement grid raiser expiry eid record)

    it "cannot be given by the user who raised the change" $ do
      reviewEndorsement grid raiser today eid submitted `shouldSatisfy` isLeftWith ReviewerRaisedChange

    it "cannot be given by a user without the permission" $ do
      reviewEndorsement grid readOnlyUser today eid submitted
        `shouldSatisfy` isLeftWith (Refused (NotPermitted GivePeerReview ReadOnly))

    it "can be given by another user, moving it to Awaiting agreement" $ do
      let reviewed = unwrap (reviewEndorsement grid reviewer today eid submitted)
      statusOfEndorsement eid reviewed `shouldBe` Just AwaitingAgreement
      fmap (endorsementReview . snd) (findEndorsement eid reviewed)
        `shouldBe` Just (Just (PeerReview (userId reviewer) today))

    it "is only for an endorsement awaiting peer review" $ do
      reviewEndorsement grid reviewer today eid record `shouldSatisfy` isLeftWith (NotInStatus Draft)

  describe "confirming an endorsement agreed" $ do
    let (eid, reviewed) = reviewedRecord

    it "records platform, user and date, once, whatever the basis" $ do
      let agreed = unwrap (confirmEndorsement grid confirmer today PlatformWhitespace NoMatch eid reviewed)
      statusOfEndorsement eid agreed `shouldBe` Just Agreed
      fmap (endorsementConfirmation . snd) (findEndorsement eid agreed)
        `shouldBe` Just (Just (BoundConfirmation (userId confirmer) today PlatformWhitespace))

    it "needs the peer review first" $ do
      let (filledId, filled) = filledDraft
          submitted = unwrap (submitEndorsement grid raiser expiry filledId filled)
      confirmEndorsement grid confirmer today PlatformPPL NoMatch filledId submitted
        `shouldSatisfy` isLeftWith (NotInStatus AwaitingPeerReview)

    it "needs the Confirm bound permission" $ do
      confirmEndorsement grid readOnlyUser today PlatformPPL NoMatch eid reviewed
        `shouldSatisfy` isLeftWith (Refused (NotPermitted ConfirmBound ReadOnly))

    it "is refused while a sanctions match is open or confirmed" $ do
      confirmEndorsement grid confirmer today PlatformPPL (PotentialMatch []) eid reviewed
        `shouldSatisfy` isLeftWith (Refused SanctionsMatchOpen)
      confirmEndorsement grid confirmer today PlatformPPL (MatchConfirmed [] (Decision (UserId 4) today "same")) eid reviewed
        `shouldSatisfy` isLeftWith (Refused SanctionsMatchConfirmed)

    it "is refused for a cancellation too" $ do
      let (change, raised) = raiseOnly empty (cancellationRequest CancelOneMrc [mrc1])
          cid = head' (endorsementIdsOf change)
          prepared = foldl (\r e -> unwrap (editEndorsement grid raiser allLineIds cid e r)) raised (readyEdits ++ [SetPremium (returned 1000)])
          submitted = unwrap (submitEndorsement grid raiser expiry cid prepared)
          reviewedCancel = unwrap (reviewEndorsement grid reviewer today cid submitted)
      confirmEndorsement grid confirmer today PlatformPPL (PotentialMatch []) cid reviewedCancel
        `shouldSatisfy` isLeftWith (Refused SanctionsMatchOpen)

    it "is allowed after a cleared match" $ do
      let cleared = MatchCleared [] (Decision (UserId 4) today "false positive")
      confirmEndorsement grid confirmer today PlatformPPL cleared eid reviewed `shouldSatisfy` isRight'

    it "can be withdrawn, putting the endorsement back out for agreement" $ do
      let agreed = unwrap (confirmEndorsement grid confirmer today PlatformPPL NoMatch eid reviewed)
          back = unwrap (unconfirmEndorsement grid confirmer eid agreed)
      statusOfEndorsement eid back `shouldBe` Just AwaitingAgreement
      fmap (endorsementConfirmation . snd) (findEndorsement eid back) `shouldBe` Just Nothing
      unconfirmEndorsement grid readOnlyUser eid agreed `shouldSatisfy` isLeftWith (Refused (NotPermitted ConfirmBound ReadOnly))

  describe "declining and withdrawing" $ do
    let (eid, reviewed) = reviewedRecord

    it "records a decline with its reason" $ do
      let declined = unwrap (declineEndorsement grid confirmer today "Leader would not agree" eid reviewed)
      statusOfEndorsement eid declined `shouldBe` Just Declined
      fmap (fmap endNoteReason . endorsementEnded . snd) (findEndorsement eid declined) `shouldBe` Just (Just "Leader would not agree")

    it "needs a reason to decline or withdraw" $ do
      declineEndorsement grid confirmer today "  " eid reviewed `shouldSatisfy` isLeftWith ReasonMissing
      withdrawEndorsement grid raiser today "" eid reviewed `shouldSatisfy` isLeftWith ReasonMissing

    it "declines only an endorsement that is out for agreement" $ do
      let (draftId, drafted) = draftRecord
      declineEndorsement grid confirmer today "x" draftId drafted `shouldSatisfy` isLeftWith (NotInStatus Draft)

    it "withdraws any open endorsement, with a reason" $ do
      let (draftId, drafted) = draftRecord
          withdrawn = unwrap (withdrawEndorsement grid raiser today "No longer needed" draftId drafted)
      statusOfEndorsement draftId withdrawn `shouldBe` Just Withdrawn

    it "cannot withdraw an Agreed endorsement: withdraw its confirmation instead" $ do
      let (change, raised) = raiseOnly empty (wordingRequest [mrc1])
          cid = head' (endorsementIdsOf change)
          agreedRecord = agreeEndorsement [SetPremium NilPremium] cid raised
      withdrawEndorsement grid raiser today "x" cid agreedRecord `shouldSatisfy` isLeftWith (EndorsementIsNotOpen Agreed)

    it "keeps a long reason to 300 characters" $ do
      let declined = unwrap (declineEndorsement grid confirmer today (T.replicate 400 "a") eid reviewed)
      fmap (fmap (T.length . endNoteReason) . endorsementEnded . snd) (findEndorsement eid declined) `shouldBe` Just (Just 300)

  describe "the status of a change" $ do
    it "is open while nothing is agreed" $ do
      let (change, _) = raiseOnly empty (wordingRequest [mrc1, mrc2])
      changeStatus change `shouldBe` ChangeOpen

    it "is part agreed, naming the MRCs outstanding" $ do
      let (change, raised) = raiseOnly empty (wordingRequest [mrc1, mrc2])
          firstId = head' (endorsementIdsOf change)
          partRecord = agreeEndorsement [SetPremium NilPremium] firstId raised
      case postBindChanges partRecord of
        (updated : _) -> changeStatus updated `shouldBe` ChangePartAgreed [mrc2]
        [] -> expectationFailure "change missing"

    it "is agreed when every endorsement is agreed" $ do
      let (change, _) = raiseAndAgree empty (wordingRequest [mrc1, mrc2]) (const [SetPremium NilPremium])
      changeStatus change `shouldBe` ChangeAgreed
      changeIsAgreed change `shouldBe` True

    it "is closed when every endorsement is declined or withdrawn" $ do
      let (change, raised) = raiseOnly empty (wordingRequest [mrc1, mrc2])
          withdraw eid record = unwrap (withdrawEndorsement grid raiser today "x" eid record)
          closed = foldr withdraw raised (endorsementIdsOf change)
      case postBindChanges closed of
        (updated : _) -> changeStatus updated `shouldBe` ChangeClosed
        [] -> expectationFailure "change missing"

    it "counts agreed endorsements for the 'changed since bound' marker" $ do
      let (_, record) = raiseAndAgree empty (wordingRequest [mrc1, mrc2]) (const [SetPremium NilPremium])
      agreedEndorsementCount (postBindChanges record) `shouldBe` 2
      agreedEndorsementCount (postBindChanges empty) `shouldBe` 0

  describe "labels" $ do
    it "names the nine fixed types and the four period statuses" $ do
      length fixedEndorsementTypes `shouldBe` 9
      map periodStatusLabel [BoundNotYetIncepted, InForce, PeriodCancelled, Expired]
        `shouldBe` ["Bound, not yet incepted", "In force", "Cancelled", "Expired"]
      endorsementTypeLabel (EndorseFirmType "Loss payee notation") `shouldBe` "Loss payee notation"
      endorsementStatusLabel AwaitingPeerReview `shouldBe` "Awaiting peer review"
      agreementBasisLabel LeaderAndParties `shouldBe` "Leader and agreement parties"
      userName (testUser 1 "x" Broker) `shouldBe` ("x" :: Text)

isRight' :: Either a b -> Bool
isRight' result = case result of
  Right _ -> True
  Left _ -> False

-- | Is this a refusal with exactly this error?
isLeftWith :: PostBindError -> Either PostBindError b -> Bool
isLeftWith expected result = case result of
  Left err -> err == expected
  Right _ -> False
