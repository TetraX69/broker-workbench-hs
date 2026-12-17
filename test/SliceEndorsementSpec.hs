{-# LANGUAGE OverloadedStrings #-}

-- | Tests for endorsing a layer's slice share, and for the effective limit in
-- force. Every figure is worked by hand.
--
-- The MRC is a 20% Quota Share across 50,000,000 xs 0: whole band
-- 50,000,000, participating 10,000,000. After an Agreed endorsement to 30%
-- it participates in 15,000,000.
module SliceEndorsementSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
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
import Workbench.Validation

empty :: PostBindRecord
empty = emptyPostBind placement

-- | M01 as a 20% Quota Share across 50,000,000, premium 200,000.
quotaBound :: BoundMrc
quotaBound =
  boundMrcFrom
    mrc1
    USD
    (unwrap (mkLayer QuotaShare (moneyOf 50000000) (moneyOf 0) >>= setLayerSliceShare (Percent 20)))
    (Percent 100)
    (unwrap (mkMrcTerms (moneyOf 200000) (Percent 10)))
    [(line1a, signed "Lead Syndicate" LeadLine 100)]

-- | A limit-type request effective on a day.
requestOn :: Day -> ChangeRequest
requestOn day = (wordingRequest [mrc1]) {requestType = EndorseLimits, requestEffective = day}

sliceTo :: Rational -> [EndorsementEdit]
sliceTo share = [SetPremium NilPremium, SetDetail (DetailSliceShare (Percent (fromRational share)))]

-- | Agree a slice-share endorsement effective on a day.
agreeSlice :: Day -> Rational -> PostBindRecord -> (EndorsementId, PostBindRecord)
agreeSlice day share record =
  let (change, agreed) = raiseAndAgree record (requestOn day) (const (sliceTo share))
   in (firstId change, agreed)

firstId :: Change -> EndorsementId
firstId change =
  case changeEndorsements change of
    (endorsement : _) -> endorsementId endorsement
    [] -> error "the change has no endorsement"

inForceOf :: PostBindRecord -> MrcInForce
inForceOf record = mrcInForce quotaBound (postBindChanges record)

may :: Day
may = fromGregorian 2026 5 1

august :: Day
august = fromGregorian 2026 8 1

spec :: Spec
spec = do
  describe "as bound" $ do
    it "records the slice share of the layer" $ do
      boundMrcSliceShare quotaBound `shouldBe` Percent 20
      boundMrcSliceShare bound1 `shouldBe` Percent 100

    it "has a whole band of 50,000,000 and participates in 10,000,000" $ do
      let now = inForceOf empty
      inForceLimit now `shouldBe` moneyOf 50000000
      inForceSliceShare now `shouldBe` Percent 20
      inForceEffectiveLimit now `shouldBe` moneyOf 10000000

    it "has an effective limit equal to the limit for a layer at 100%" $ do
      let now = mrcInForce bound1 []
      inForceEffectiveLimit now `shouldBe` inForceLimit now
      inForceEffectiveLimit now `shouldBe` moneyOf 25000000

  describe "an Agreed slice-share endorsement" $ do
    let (_, agreed) = agreeSlice may 30 empty
        now = inForceOf agreed

    it "moves the slice share to 30% and the effective limit to 15,000,000" $ do
      inForceSliceShare now `shouldBe` Percent 30
      inForceEffectiveLimit now `shouldBe` moneyOf 15000000

    it "leaves the whole band and the attachment alone" $ do
      inForceLimit now `shouldBe` moneyOf 50000000
      inForceAttachment now `shouldBe` moneyOf 0

    it "makes no premium on its own, since it was raised at nil" $ do
      inForcePremium now `shouldBe` moneyOf 200000

    it "counts as one Agreed endorsement" $ do
      inForceAgreedCount now `shouldBe` 1

    it "leaves another MRC alone" $ do
      inForceSliceShare (mrcInForce bound2 (postBindChanges agreed)) `shouldBe` Percent 100

  describe "withdrawing the confirmation" $ do
    it "puts back the prior slice share and the prior effective limit" $ do
      let (eid, agreed) = agreeSlice may 30 empty
          withdrawn = unwrap (unconfirmEndorsement grid confirmer eid agreed)
      inForceSliceShare (inForceOf withdrawn) `shouldBe` Percent 20
      inForceEffectiveLimit (inForceOf withdrawn) `shouldBe` moneyOf 10000000

    it "falls back to the earlier endorsement when a later one is withdrawn" $ do
      let (_, first') = agreeSlice may 30 empty
          (secondId, both) = agreeSlice august 25 first'
          withdrawn = unwrap (unconfirmEndorsement grid confirmer secondId both)
      inForceSliceShare (inForceOf both) `shouldBe` Percent 25
      inForceEffectiveLimit (inForceOf both) `shouldBe` moneyOf 12500000
      inForceSliceShare (inForceOf withdrawn) `shouldBe` Percent 30
      inForceEffectiveLimit (inForceOf withdrawn) `shouldBe` moneyOf 15000000

  describe "an endorsement that is not Agreed" $ do
    let (change, raised) = raiseOnly empty (requestOn may)
        eid = firstId change
        set edit record = unwrap (editEndorsement grid raiser allLineIds eid edit record)
        drafted = set (SetDetail (DetailSliceShare (Percent 30))) (set (SetPremium NilPremium) (set (SetBasis LeaderOnly) raised))

    it "does not move anything while it is a Draft" $ do
      inForceSliceShare (inForceOf drafted) `shouldBe` Percent 20

    it "does not move anything while it awaits peer review or agreement" $ do
      let submitted = unwrap (submitEndorsement grid raiser expiry eid drafted)
          reviewed = unwrap (reviewEndorsement grid reviewer today eid submitted)
      inForceSliceShare (inForceOf submitted) `shouldBe` Percent 20
      inForceSliceShare (inForceOf reviewed) `shouldBe` Percent 20

    it "does not move anything when it is declined" $ do
      let submitted = unwrap (submitEndorsement grid raiser expiry eid drafted)
          reviewed = unwrap (reviewEndorsement grid reviewer today eid submitted)
          declined = unwrap (declineEndorsement grid confirmer today "Carriers did not agree" eid reviewed)
      inForceSliceShare (inForceOf declined) `shouldBe` Percent 20

    it "can be submitted: a slice share is a complete limit-type detail" $ do
      submitEndorsement grid raiser expiry eid drafted `shouldSatisfy` isRight'

  describe "the audit trail of slice shares" $ do
    it "records the share before and after, with the endorsement and the effective date" $ do
      let (eid, agreed) = agreeSlice may 30 empty
      sliceShareHistory quotaBound (postBindChanges agreed)
        `shouldBe` [SliceShareChange eid may (Percent 20) (Percent 30)]

    it "chains each endorsement's 'before' to the one ahead of it, by effective date" $ do
      -- The August change is raised first; the May change still comes first in the trail.
      let (augustId, afterAugust) = agreeSlice august 25 empty
          (mayId, both) = agreeSlice may 30 afterAugust
      sliceShareHistory quotaBound (postBindChanges both)
        `shouldBe` [SliceShareChange mayId may (Percent 20) (Percent 30), SliceShareChange augustId august (Percent 30) (Percent 25)]

    it "drops a withdrawn endorsement and re-chains the rest" $ do
      let (mayId, first') = agreeSlice may 30 empty
          (augustId, both) = agreeSlice august 25 first'
          withdrawn = unwrap (unconfirmEndorsement grid confirmer mayId both)
      sliceShareHistory quotaBound (postBindChanges withdrawn)
        `shouldBe` [SliceShareChange augustId august (Percent 20) (Percent 25)]

    it "is empty when no slice share was endorsed" $ do
      sliceShareHistory quotaBound [] `shouldBe` []

    it "ignores limit endorsements" $ do
      let (_, limitRecord) = raiseAndAgree empty (requestOn may) (const [SetPremium NilPremium, SetDetail (DetailLimits (Just (moneyOf 60000000)) Nothing)])
      sliceShareHistory quotaBound (postBindChanges limitRecord) `shouldBe` []

  describe "the effective limit follows a limit endorsement too" $ do
    it "is 12,000,000 when the band goes to 60,000,000 at 20%" $ do
      let (_, record) = raiseAndAgree empty (requestOn may) (const [SetPremium NilPremium, SetDetail (DetailLimits (Just (moneyOf 60000000)) Nothing)])
      inForceLimit (inForceOf record) `shouldBe` moneyOf 60000000
      inForceEffectiveLimit (inForceOf record) `shouldBe` moneyOf 12000000
      inForceSliceShare (inForceOf record) `shouldBe` Percent 20

    it "is 18,000,000 after both a limit change to 60,000,000 and a share change to 30%" $ do
      let (_, limitRecord) = raiseAndAgree empty (requestOn may) (const [SetPremium NilPremium, SetDetail (DetailLimits (Just (moneyOf 60000000)) Nothing)])
          (_, both) = agreeSlice august 30 limitRecord
      inForceEffectiveLimit (inForceOf both) `shouldBe` moneyOf 18000000

    it "rounds the effective limit to the cent" $ do
      -- 33.335% of 1,000.00 is 333.35 exactly; of 100.00 it is 33.335, which rounds to 33.34.
      let (_, record) = raiseAndAgree empty (requestOn may) (const [SetPremium NilPremium, SetDetail (DetailLimits (Just (moneyOf 100)) Nothing)])
          (_, shared) = agreeSlice august 33.335 record
      inForceEffectiveLimit (inForceOf shared) `shouldBe` Money 33.34

  describe "refusing a bad slice share" $ do
    let (change, raised) = raiseOnly empty (requestOn may)
        eid = firstId change
        edit detail = editEndorsement grid raiser allLineIds eid (SetDetail detail) raised

    it "refuses nil, a negative share, and more than 100%" $ do
      edit (DetailSliceShare (Percent 0)) `shouldSatisfy` isLeftWith (ShareMustBeAboveNilUpTo100 (Percent 0))
      edit (DetailSliceShare (Percent (-5))) `shouldSatisfy` isLeftWith (ShareMustBeAboveNilUpTo100 (Percent (-5)))
      edit (DetailSliceShare (Percent 100.01)) `shouldSatisfy` isLeftWith (ShareMustBeAboveNilUpTo100 (Percent 100.01))

    it "accepts just above nil and exactly 100%" $ do
      edit (DetailSliceShare (Percent 0.01)) `shouldSatisfy` isRight'
      edit (DetailSliceShare (Percent 100)) `shouldSatisfy` isRight'

    it "refuses a slice share on an endorsement of another type" $ do
      let (otherChange, otherRaised) = raiseOnly empty (wordingRequest [mrc1])
      editEndorsement grid raiser allLineIds (firstId otherChange) (SetDetail (DetailSliceShare (Percent 30))) otherRaised
        `shouldSatisfy` isLeftWith DetailDoesNotMatchType

    it "still refuses a limit of nil and a negative attachment, as before" $ do
      edit (DetailLimits (Just (moneyOf 0)) Nothing) `shouldSatisfy` isLeftWith NewLimitMustBePositive
      edit (DetailLimits Nothing (Just (moneyOf (-1)))) `shouldSatisfy` isLeftWith NewAttachmentCannotBeNegative

    it "still asks a limit-type endorsement for something to change before it is submitted" $ do
      let ready = unwrap (editEndorsement grid raiser allLineIds eid (SetPremium NilPremium) (unwrap (editEndorsement grid raiser allLineIds eid (SetBasis LeaderOnly) raised)))
      submitEndorsement grid raiser expiry eid ready `shouldSatisfy` isLeftWith (StillNeeded [MissingLimitOrAttachment])

  describe "labels and messages" $ do
    it "names the type for a limit, attachment or slice share" $ do
      endorsementTypeLabel EndorseLimits `shouldBe` "Limit, attachment or slice share"

    it "keeps the nine fixed types" $ do
      length fixedEndorsementTypes `shouldBe` 9

    it "tells the broker a slice share is still needed" $ do
      explain (PostBindProblem (StillNeeded [MissingLimitOrAttachment])) `shouldSatisfy` T.isInfixOf "slice share"

isRight' :: Either a b -> Bool
isRight' result = case result of
  Right _ -> True
  Left _ -> False

isLeftWith :: Eq e => e -> Either e a -> Bool
isLeftWith expected result = case result of
  Left err -> err == expected
  Right _ -> False

_unusedText :: Text
_unusedText = ""
