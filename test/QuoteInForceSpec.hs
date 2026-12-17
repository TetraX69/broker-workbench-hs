{-# LANGUAGE OverloadedStrings #-}

-- | Tests for a quote built from the MRCs in force. Every figure is worked by
-- hand.
--
-- M01 is a 20% Quota Share across 50,000,000, premium 200,000 at 100%, brokerage
-- 10%, one line signed 100%. In force as bound it participates in 10,000,000:
-- rate on line 200,000 / 10,000,000 = 2.0000%.
--
-- After an Agreed slice-share endorsement to 30% it participates in 15,000,000
-- (1.3333%); after a limit endorsement to 60,000,000 at 20% in 12,000,000
-- (1.6667%).
module QuoteInForceSpec (spec) where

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
import Workbench.QuoteTotal
import Workbench.QuoteTotal.InForce
import Workbench.Render.Invoice
import Workbench.Validation

empty :: PostBindRecord
empty = emptyPostBind placement

quotaBound :: BoundMrc
quotaBound =
  boundMrcFrom
    mrc1
    USD
    (unwrap (mkLayer QuotaShare (moneyOf 50000000) (moneyOf 0) >>= setLayerSliceShare (Percent 20)))
    (Percent 100)
    (unwrap (mkMrcTerms (moneyOf 200000) (Percent 10)))
    [(line1a, signed "Lead Syndicate" LeadLine 100)]

inForceOf :: PostBindRecord -> MrcInForce
inForceOf record = mrcInForce quotaBound (postBindChanges record)

limitsRequest :: Day -> ChangeRequest
limitsRequest day = (wordingRequest [mrc1]) {requestType = EndorseLimits, requestEffective = day}

agreeLimits :: Day -> [EndorsementEdit] -> PostBindRecord -> (EndorsementId, PostBindRecord)
agreeLimits day edits record =
  let (change, agreed) = raiseAndAgree record (limitsRequest day) (const edits)
   in (firstId change, agreed)

-- | Raise a change and agree every endorsement under it, with the same edits.
agreeOn :: ChangeRequest -> [EndorsementEdit] -> PostBindRecord -> PostBindRecord
agreeOn request edits record = snd (raiseAndAgree record request (const edits))

firstId :: Change -> EndorsementId
firstId change =
  case changeEndorsements change of
    (endorsement : _) -> endorsementId endorsement
    [] -> error "the change has no endorsement"

slice :: Rational -> [EndorsementEdit]
slice share = [SetPremium NilPremium, SetDetail (DetailSliceShare (Percent (fromRational share)))]

limitTo :: Integer -> [EndorsementEdit]
limitTo limit = [SetPremium NilPremium, SetDetail (DetailLimits (Just (moneyOf limit)) Nothing)]

limitToFor :: Integer -> EndorsementPremium -> [EndorsementEdit]
limitToFor limit premium = [SetPremium premium, SetDetail (DetailLimits (Just (moneyOf limit)) Nothing)]

may, august :: Day
may = fromGregorian 2026 5 1
august = fromGregorian 2026 8 1

quoteFor :: PostBindRecord -> QuoteSummary
quoteFor record = quoteOfInForce [(QuotaShare, inForceOf record)]

quoteOfInForce :: [(LayerType, MrcInForce)] -> QuoteSummary
quoteOfInForce mrcs = unwrap (buildQuoteFromInForce mrcs [] RemunerationBrokerage NoSurplusLinesTax)

figuresFor :: MrcId -> QuoteSummary -> Maybe MrcLayerFigures
figuresFor mrcId summary =
  case [figure | figure <- quoteMrcLayerFigures summary, mrcFiguresMrc figure == mrcId] of
    (found : _) -> Just found
    [] -> Nothing

rolOf :: QuoteSummary -> Maybe (Maybe Percent)
rolOf summary = fmap mrcFiguresRateOnLine (figuresFor mrc1 summary)

effectiveLimitOf :: QuoteSummary -> Maybe (Maybe Money)
effectiveLimitOf summary = fmap mrcFiguresEffectiveLimit (figuresFor mrc1 summary)

markdownFor :: QuoteSummary -> Text
markdownFor summary =
  renderQuoteInvoiceMarkdown
    (unwrap (mkInvoiceInput (headerFor "Wrenfield Solar Holdings LLC") summary Nothing False))
  where
    headerFor insured =
      unwrap
        ( mkPlacementHeader
            (ClientId "SC-000036")
            placement
            insured
            (fromGregorian 2026 1 1)
            (fromGregorian 2026 12 31)
            RemunerationBrokerage
        )

has :: Text -> Text -> Bool
has needle haystack = needle `T.isInfixOf` haystack

isLeft' :: Either a b -> Bool
isLeft' result = case result of
  Left _ -> True
  Right _ -> False

spec :: Spec
spec = do
  describe "a quote from the MRC as bound" $ do
    let summary = quoteFor empty

    it "takes the premium and brokerage from the record in force" $ do
      quoteGrossPlacedPremium summary `shouldBe` moneyOf 200000
      quoteBrokerage summary `shouldBe` moneyOf 20000
      quoteMrcPremiums summary `shouldBe` [(mrc1, moneyOf 200000)]

    it "shows the effective limit and the rate on line" $ do
      effectiveLimitOf summary `shouldBe` Just (Just (moneyOf 10000000))
      rolOf summary `shouldBe` Just (Just (Percent 2))

    it "agrees with the in-force record, to the cent" $ do
      let now = inForceOf empty
      quoteGrossPlacedPremium summary `shouldBe` inForcePremium now
      quoteBrokerage summary `shouldBe` inForceEarnings now

    it "reconciles" $ do
      quoteReconciles summary `shouldBe` True

    it "shows the single carrier's share" $ do
      map marketShareMarket (quoteMarketShares summary) `shouldBe` ["Lead Syndicate"]
      map marketSharePremium (quoteMarketShares summary) `shouldBe` [moneyOf 200000]

    it "is the same quote as one built by hand from the bound figures" $ do
      let terms = unwrap (mkMrcTerms (moneyOf 200000) (Percent 10))
          byHand =
            withMrcLayer
              (unwrap (mkLayer QuotaShare (moneyOf 50000000) (moneyOf 0) >>= setLayerSliceShare (Percent 20)))
              (mkQuoteMrc mrc1 USD (placeMrc terms [signed "Lead Syndicate" LeadLine 100]))
          handQuote = unwrap (buildQuote (mkQuoteInput [byHand] [] RemunerationBrokerage NoSurplusLinesTax))
      summary `shouldBe` handQuote

  describe "a mid-term slice-share endorsement" $ do
    let (_, agreed) = agreeLimits may (slice 30) empty
        summary = quoteFor agreed

    it "moves the effective limit to 15,000,000 and the rate on line to 1.3333%" $ do
      effectiveLimitOf summary `shouldBe` Just (Just (moneyOf 15000000))
      rolOf summary `shouldBe` Just (Just (Percent 1.3333))

    it "leaves the premium alone, since it was raised at nil" $ do
      quoteGrossPlacedPremium summary `shouldBe` moneyOf 200000

    it "flows into the invoice" $ do
      let asBound = markdownFor (quoteFor empty)
          afterChange = markdownFor summary
      asBound `shouldSatisfy` has "| SC-000036-P01-M01 | $10,000,000.00 | 2.0000% | $200,000.00 |"
      afterChange `shouldSatisfy` has "| SC-000036-P01-M01 | $15,000,000.00 | 1.3333% | $200,000.00 |"
      afterChange `shouldNotSatisfy` has "$10,000,000.00"

    it "goes back when the confirmation is withdrawn" $ do
      let (eid, agreed') = agreeLimits may (slice 30) empty
          withdrawn = unwrap (unconfirmEndorsement grid confirmer eid agreed')
      effectiveLimitOf (quoteFor withdrawn) `shouldBe` Just (Just (moneyOf 10000000))
      rolOf (quoteFor withdrawn) `shouldBe` Just (Just (Percent 2))

  describe "a mid-term limit endorsement" $ do
    let (_, agreed) = agreeLimits may (limitTo 60000000) empty
        summary = quoteFor agreed

    it "moves the effective limit to 12,000,000 and the rate on line to 1.6667%" $ do
      effectiveLimitOf summary `shouldBe` Just (Just (moneyOf 12000000))
      rolOf summary `shouldBe` Just (Just (Percent 1.6667))

    it "does both when a limit and a slice share are endorsed: 60,000,000 at 30% is 18,000,000" $ do
      let (_, both) = agreeLimits august (slice 30) agreed
      effectiveLimitOf (quoteFor both) `shouldBe` Just (Just (moneyOf 18000000))
      rolOf (quoteFor both) `shouldBe` Just (Just (Percent 1.1111))

  describe "a mid-term endorsement with premium" $ do
    -- Limit to 60,000,000 for an additional premium of 50,000: premium in
    -- force 250,000, brokerage 20,000 + 10% of 50,000 = 25,000.
    let (_, agreed) = agreeLimits may (limitToFor 60000000 (additional 50000)) empty
        summary = quoteFor agreed

    it "takes the premium in force and the earnings in force" $ do
      quoteGrossPlacedPremium summary `shouldBe` moneyOf 250000
      quoteBrokerage summary `shouldBe` moneyOf 25000
      quoteGrossPlacedPremium summary `shouldBe` inForcePremium (inForceOf agreed)
      quoteBrokerage summary `shouldBe` inForceEarnings (inForceOf agreed)

    it "works the rate on line on the premium in force: 250,000 / 12,000,000 = 2.0833%" $ do
      rolOf summary `shouldBe` Just (Just (Percent 2.0833))

    it "reconciles" $ do
      quoteReconciles summary `shouldBe` True

    it "shows a return premium too: 150,000 left, 15,000 brokerage" $ do
      let (_, returnedRecord) = agreeLimits may (limitToFor 20000000 (returned 50000)) empty
          returnedQuote = quoteFor returnedRecord
      quoteGrossPlacedPremium returnedQuote `shouldBe` moneyOf 150000
      quoteBrokerage returnedQuote `shouldBe` moneyOf 15000
      -- 150,000 over 20% of 20,000,000 = 4,000,000 is 3.75%.
      rolOf returnedQuote `shouldBe` Just (Just (Percent 3.75))

  describe "the 100% premium in force" $ do
    it "is the figure of record as bound when nothing has moved the premium" $ do
      premiumAtHundredInForce (inForceOf empty) `shouldBe` moneyOf 200000
      let (_, nilAgreed) = agreeLimits may (slice 30) empty
      premiumAtHundredInForce (inForceOf nilAgreed) `shouldBe` moneyOf 200000

    it "is not worked back when no endorsement premium has moved it, even if that would differ by a cent" $ do
      -- 1,000.01 at 100%, one line at 33.3%: placed is 333.00 (333.00333 rounded).
      -- Working back from 333.00 would give 1,000.00, not the figure of record.
      let third =
            boundMrcFrom
              mrc1
              USD
              (unwrap (mkLayer Primary (moneyOf 25000000) (moneyOf 0)))
              (Percent 33.3)
              (unwrap (mkMrcTerms (Money 1000.01) (Percent 10)))
              [(line1a, signed "Lead Syndicate" LeadLine 33.3)]
          now = mrcInForce third []
      inForcePremium now `shouldBe` Money 333.00
      premiumAtHundredInForce now `shouldBe` Money 1000.01

    it "is worked back from the premium in force and the signed share after an endorsement premium" $ do
      -- One line at 50%, premium 1,000,000 at 100%: placed 500,000. An additional
      -- premium of 100,000 placed makes 600,000 placed, so 1,200,000 at 100%.
      let half =
            boundMrcFrom
              mrc1
              USD
              (unwrap (mkLayer Primary (moneyOf 25000000) (moneyOf 0)))
              (Percent 50)
              (unwrap (mkMrcTerms (moneyOf 1000000) (Percent 10)))
              [(line1a, signed "Lead Syndicate" LeadLine 50)]
          (_, record) = agreeLimits may (limitToFor 30000000 (additional 100000)) empty
          now = mrcInForce half (postBindChanges record)
      inForcePremium now `shouldBe` moneyOf 600000
      premiumAtHundredInForce now `shouldBe` moneyOf 1200000

  describe "the carriers' shares" $ do
    it "splits the premium and brokerage in force over the lines still bound" $ do
      let now = mrcInForce bound1 []
          summary = quoteOfInForce [(ExcessOfLoss, now)]
      map marketSharePremium (quoteMarketShares summary) `shouldBe` [moneyOf 600000, moneyOf 400000]
      map marketShareBrokerage (quoteMarketShares summary) `shouldBe` [moneyOf 60000, moneyOf 40000]

    it "follows an endorsement premium, to the cent, with the odd cent on the largest line" $ do
      -- 1,000,000 plus an additional premium of 1: 1,000,001 split 60/40 is
      -- 600,000.60 and 400,000.40 exactly.
      let (_, record) = raiseAndAgree empty (limitsRequest may) (const (limitToFor 25000000 (additional 1)))
          now = mrcInForce bound1 (postBindChanges record)
          summary = quoteOfInForce [(ExcessOfLoss, now)]
      sumMoney (map marketSharePremium (quoteMarketShares summary)) `shouldBe` inForcePremium now
      sumMoney (map marketShareBrokerage (quoteMarketShares summary)) `shouldBe` inForceEarnings now
      quoteReconciles summary `shouldBe` True

  describe "an odd cent between two equal lines" $ do
    -- Two 50% lines, premium 1,000.00. An additional premium of 0.01 makes
    -- 1,000.01; half of that rounds to 500.01 each, which is a cent too much,
    -- so the first (earliest) of the equal lines takes it back: 500.00 and 500.01.
    let halves =
          boundMrcFrom
            mrc1
            USD
            (unwrap (mkLayer Primary (moneyOf 25000000) (moneyOf 0)))
            (Percent 100)
            (unwrap (mkMrcTerms (moneyOf 1000) (Percent 10)))
            [(line1a, signed "Alpha" LeadLine 50), (line1b, signed "Beta" FollowLine 50)]
        record = agreeOn (wordingRequest [mrc1]) {requestType = EndorsePremium} [SetPremium (unwrap (additionalPremium (Money 0.01)))] empty
        now = mrcInForce halves (postBindChanges record)
        summary = quoteOfInForce [(Primary, now)]

    it "keeps the premium in force at 1,000.01" $ do
      inForcePremium now `shouldBe` Money 1000.01

    it "gives the odd cent to the later line, so the shares add up exactly" $ do
      map marketSharePremium (quoteMarketShares summary) `shouldBe` [Money 500.00, Money 500.01]
      sumMoney (map marketSharePremium (quoteMarketShares summary)) `shouldBe` Money 1000.01

    it "still reconciles" $ do
      quoteReconciles summary `shouldBe` True

  describe "an odd cent between unequal lines" $ do
    -- Premium 0.05 over lines of 30% and 70%: 0.015 rounds to 0.02 and 0.035 to
    -- 0.04, which is a cent too much, so the larger line (the second) gives it back.
    it "takes the odd cent from the largest line, not the first" $ do
      let unequal =
            boundMrcFrom
              mrc1
              USD
              (unwrap (mkLayer Primary (moneyOf 25000000) (moneyOf 0)))
              (Percent 100)
              (unwrap (mkMrcTerms (Money 0.05) (Percent 10)))
              [(line1a, signed "Alpha" LeadLine 30), (line1b, signed "Beta" FollowLine 70)]
          summary = quoteOfInForce [(Primary, mrcInForce unequal [])]
      map marketSharePremium (quoteMarketShares summary) `shouldBe` [Money 0.02, Money 0.03]
      sumMoney (map marketSharePremium (quoteMarketShares summary)) `shouldBe` Money 0.05

  describe "the placement behind a quote line" $ do
    it "carries the signed total of the lines in force" $ do
      let half =
            boundMrcFrom
              mrc1
              USD
              (unwrap (mkLayer Primary (moneyOf 25000000) (moneyOf 0)))
              (Percent 50)
              (unwrap (mkMrcTerms (moneyOf 1000000) (Percent 10)))
              [(line1a, signed "Lead Syndicate" LeadLine 50)]
      fmap (mrcPlacementSignedTotal . quoteMrcPlacement) (quoteMrcFromInForce Primary (mrcInForce half []))
        `shouldBe` Right (Percent 50)

  describe "refusals" $ do
    it "refuses an MRC with no bound line in force, naming it" $ do
      let cancelled = agreeOn (cancellationRequest CancelOneMrc [mrc1]) [SetPremium NilPremium] empty
          now = mrcInForce bound1 (postBindChanges cancelled)
      buildQuoteFromInForce [(ExcessOfLoss, now)] [] RemunerationBrokerage NoSurplusLinesTax
        `shouldBe` Left (NoLinesInForce mrc1)
      explain (QuoteInForceProblem (NoLinesInForce mrc1)) `shouldSatisfy` has "no bound line in force"

    it "refuses a layer in force that is not valid for its type" $ do
      -- A Quota Share cannot be endorsed to attach above nil.
      let record = agreeOn (limitsRequest may) [SetPremium NilPremium, SetDetail (DetailLimits Nothing (Just (moneyOf 5000000)))] empty
      case buildQuoteFromInForce [(QuotaShare, inForceOf record)] [] RemunerationBrokerage NoSurplusLinesTax of
        Left (InForceLayerRefused mrc (MustAttachAtZero QuotaShare _)) -> mrc `shouldBe` mrc1
        other -> expectationFailure ("expected a refused layer, got " ++ show (fmap (const ()) other))

    it "gives the same MRC a valid layer when the type allows that attachment" $ do
      let record = agreeOn (limitsRequest may) [SetPremium NilPremium, SetDetail (DetailLimits Nothing (Just (moneyOf 5000000)))] empty
      isLeft' (buildQuoteFromInForce [(ExcessOfLoss, inForceOf record)] [] RemunerationBrokerage NoSurplusLinesTax) `shouldBe` False

    it "says why a layer is refused, in plain words" $ do
      explain (QuoteInForceProblem (InForceLayerRefused mrc1 (MustAttachAtZero QuotaShare (moneyOf 5000000))))
        `shouldSatisfy` has "not a valid layer"
      explain (QuoteInForceProblem (InForceQuoteRefused QuoteHasNoMrcs)) `shouldSatisfy` (not . T.null)

    it "refuses no MRCs" $ do
      buildQuoteFromInForce [] [] RemunerationBrokerage NoSurplusLinesTax `shouldBe` Left (InForceQuoteRefused QuoteHasNoMrcs)

    it "refuses MRCs in different currencies" $ do
      let usd' = mrcInForce bound1 []
          cad' = mrcInForce bound2InCad []
      case buildQuoteFromInForce [(ExcessOfLoss, usd'), (Primary, cad')] [] RemunerationBrokerage NoSurplusLinesTax of
        Left (InForceQuoteRefused (QuoteMixedCurrencies _)) -> pure ()
        other -> expectationFailure ("expected mixed currencies, got " ++ show (fmap (const ()) other))

  describe "two MRCs together" $ do
    it "quotes both, each with its own figures, in the order given" $ do
      let first' = inForceOf empty
          second' = mrcInForce bound2 []
          summary = quoteOfInForce [(QuotaShare, first'), (Primary, second')]
      map fst (quoteMrcPremiums summary) `shouldBe` [mrc1, mrc2]
      quoteGrossPlacedPremium summary `shouldBe` moneyOf 700000
      -- M02: 500,000 over a 10,000,000 primary is 5.0000%.
      fmap mrcFiguresRateOnLine (figuresFor mrc2 summary) `shouldBe` Just (Just (Percent 5))
      fmap mrcFiguresEffectiveLimit (figuresFor mrc2 summary) `shouldBe` Just (Just (moneyOf 10000000))
      quoteReconciles summary `shouldBe` True
