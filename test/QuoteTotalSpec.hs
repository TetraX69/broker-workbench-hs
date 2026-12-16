{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the quote total. Every figure is worked by hand.
--
-- The placement used throughout:
--
-- > M01  premium 1,000,000  brokerage 10%   Lead Syndicate 60%, Follow Co 40%
-- > M02  premium   500,000  brokerage 20%   Solo Insurer 100%
--
-- so gross placed premium is 1,500,000 and brokerage is 100,000 + 100,000 = 200,000.
module QuoteTotalSpec (spec) where

import Data.Text (Text)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Line
import Workbench.Money
import Workbench.Pricing
import Workbench.QuoteTotal
import Workbench.Tax

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

-- | Place an MRC: premium, brokerage percent, and (market, signed percent) lines.
placed :: Integer -> Integer -> [(Text, Integer)] -> MrcPlacement
placed premium brokerage shares =
  let terms = unwrap (mkMrcTerms (usd premium) (Percent (fromInteger brokerage)))
      line (market, share) =
        let written = Percent (fromInteger share)
         in unwrap (setSignedShare False written (unwrap (mkLine market LeadLine written)))
   in placeMrc terms (map line shares)

mrc :: Text -> Currency -> MrcPlacement -> QuoteMrc
mrc name currency placement = QuoteMrc (MrcId name) currency placement

mrcs :: [QuoteMrc]
mrcs =
  [ mrc "SC-000036-P01-M01" USD (placed 1000000 10 [("Lead Syndicate", 60), ("Follow Co", 40)])
  , mrc "SC-000036-P01-M02" USD (placed 500000 20 [("Solo Insurer", 100)])
  ]

state :: Text -> StateCode
state code = unwrap (mkStateCode code)

-- | The tax table, with the insured based in the given state.
taxedIn :: Text -> TaxTreatment
taxedIn code = SurplusLinesTaxed defaultTaxTable (PlacementTaxState (state code) Nothing)

fee :: Text -> Integer -> Bool -> QuoteFee
fee name amount taxable = unwrap (mkQuoteFee name (usd amount) taxable)

-- | A 5,000 taxable policy fee and a 2,000 inspection fee that is not taxable.
fees :: [QuoteFee]
fees = [fee "Policy fee" 5000 True, fee "Inspection fee" 2000 False]

quote :: Remuneration -> TaxTreatment -> [QuoteFee] -> QuoteSummary
quote remuneration treatment feeList =
  unwrap (buildQuote (QuoteInput mrcs feeList remuneration treatment))

spec :: Spec
spec = do
  describe "gross placed premium and brokerage" $ do
    let summary = quote RemunerationBrokerage NoSurplusLinesTax []

    it "adds up premium placed on each MRC" $ do
      quoteGrossPlacedPremium summary `shouldBe` usd 1500000
      quoteMrcPremiums summary
        `shouldBe` [(MrcId "SC-000036-P01-M01", usd 1000000), (MrcId "SC-000036-P01-M02", usd 500000)]

    it "takes brokerage on premium, before taxes and fees" $ do
      quoteBrokerage summary `shouldBe` usd 200000

    it "is in the currency of the MRCs" $ do
      quoteCurrency summary `shouldBe` USD

  describe "a Florida surplus lines quote on brokerage" $ do
    let summary = quote RemunerationBrokerage (taxedIn "FL") fees

    it "keeps the fees apart, and says how much is taxable" $ do
      quoteTotalFees summary `shouldBe` usd 7000
      quoteTaxableFees summary `shouldBe` usd 5000
      map quoteFeeName (quoteFees summary) `shouldBe` ["Policy fee", "Inspection fee"]

    it "itemises the taxes on premium plus taxable fees (1,505,000)" $ do
      let items = maybe [] taxStatementLines (quoteTaxStatement summary)
      map taxLineBase items `shouldBe` [usd 1505000, usd 1505000]
      map taxLineAmount items `shouldBe` [usd 74347, usd 903]
      quoteTotalTaxes summary `shouldBe` usd 75250

    it "gives the gross total payable by the insured" $ do
      -- 1,500,000 premium + 7,000 fees + 75,250 taxes.
      quoteGrossTotalPayable summary `shouldBe` usd 1582250

    it "pays the markets the premium less brokerage" $ do
      quoteBrokerEarnings summary `shouldBe` usd 200000
      quoteNetPayableToMarkets summary `shouldBe` usd 1300000
      quoteRemunerationFee summary `shouldBe` usd 0

    it "adds up: net to markets + taxes + fees + earnings = gross total" $ do
      quoteReconciles summary `shouldBe` True
      sumMoney [quoteNetPayableToMarkets summary, quoteTotalTaxes summary, quoteTotalFees summary, quoteBrokerEarnings summary]
        `shouldBe` quoteGrossTotalPayable summary

    it "files the tax in the state of filing" $ do
      fmap taxStatementState (quoteTaxStatement summary) `shouldBe` Just (state "FL")

  describe "the state of filing" $ do
    it "uses the override when the placement has one" $ do
      let treatment = SurplusLinesTaxed defaultTaxTable (PlacementTaxState (state "TX") (Just (state "FL")))
          summary = quote RemunerationBrokerage treatment []
      fmap taxStatementState (quoteTaxStatement summary) `shouldBe` Just (state "FL")
      quoteTotalTaxes summary `shouldBe` usd 75000

  describe "an Illinois quote" $ do
    it "charges Fire Marshal tax on premium only and the other lines on premium plus fees" $ do
      let summary = quote RemunerationBrokerage (taxedIn "IL") fees
          items = maybe [] taxStatementLines (quoteTaxStatement summary)
      map taxLineBase items `shouldBe` [usd 1505000, usd 1505000, usd 1500000]
      map taxLineAmount items `shouldBe` [usd 52675, usd 602, usd 15000]
      quoteTotalTaxes summary `shouldBe` usd 68277
      quoteGrossTotalPayable summary `shouldBe` usd 1575277
      quoteReconciles summary `shouldBe` True

  describe "an admitted placement" $ do
    it "has no surplus lines tax or stamping fee" $ do
      let summary = quote RemunerationBrokerage NoSurplusLinesTax fees
      quoteTaxStatement summary `shouldBe` Nothing
      quoteTotalTaxes summary `shouldBe` usd 0
      quoteGrossTotalPayable summary `shouldBe` usd 1507000
      quoteReconciles summary `shouldBe` True

  describe "capped brokerage" $ do
    it "keeps back no more than the cap, so the markets net more" $ do
      let summary = quote (RemunerationCapped (usd 150000)) (taxedIn "FL") fees
      quoteBrokerage summary `shouldBe` usd 200000
      quoteBrokerEarnings summary `shouldBe` usd 150000
      quoteNetPayableToMarkets summary `shouldBe` usd 1350000
      quoteGrossTotalPayable summary `shouldBe` usd 1582250
      quoteReconciles summary `shouldBe` True

    it "keeps back the whole brokerage when it is under the cap" $ do
      let summary = quote (RemunerationCapped (usd 250000)) (taxedIn "FL") fees
      quoteBrokerEarnings summary `shouldBe` usd 200000
      quoteNetPayableToMarkets summary `shouldBe` usd 1300000

  describe "a Fee account" $ do
    let summary = quote (RemunerationFee (usd 25000)) (taxedIn "FL") fees

    it "pays the markets the whole premium, and the insured pays the fee on top" $ do
      quoteBrokerEarnings summary `shouldBe` usd 25000
      quoteRemunerationFee summary `shouldBe` usd 25000
      quoteNetPayableToMarkets summary `shouldBe` usd 1500000
      -- 1,500,000 premium + 7,000 fees + 75,250 taxes + 25,000 broker fee.
      quoteGrossTotalPayable summary `shouldBe` usd 1607250

    it "does not tax the broker fee: the tax base is the same as on brokerage" $ do
      quoteTotalTaxes summary `shouldBe` usd 75250
      quoteTaxableFees summary `shouldBe` usd 5000

    it "still adds up" $ do
      quoteReconciles summary `shouldBe` True

  describe "shares by market" $ do
    it "shows each market's premium and brokerage" $ do
      quoteMarketShares (quote RemunerationBrokerage NoSurplusLinesTax [])
        `shouldBe` [ MarketShare "Lead Syndicate" (usd 600000) (usd 60000)
                   , MarketShare "Follow Co" (usd 400000) (usd 40000)
                   , MarketShare "Solo Insurer" (usd 500000) (usd 100000)
                   ]

    it "adds a market's lines together when it signs on more than one MRC" $ do
      let shared =
            [ mrc "M01" USD (placed 1000000 10 [("Lead Syndicate", 60), ("Follow Co", 40)])
            , mrc "M02" USD (placed 500000 20 [("Lead Syndicate", 50), ("Solo Insurer", 50)])
            ]
          summary = unwrap (buildQuote (QuoteInput shared [] RemunerationBrokerage NoSurplusLinesTax))
      quoteMarketShares summary
        `shouldBe` [ MarketShare "Lead Syndicate" (usd 850000) (usd 110000)
                   , MarketShare "Follow Co" (usd 400000) (usd 40000)
                   , MarketShare "Solo Insurer" (usd 250000) (usd 50000)
                   ]

    it "adds up to the gross placed premium and the brokerage" $ do
      let summary = quote RemunerationBrokerage NoSurplusLinesTax []
      sumMoney (map marketSharePremium (quoteMarketShares summary)) `shouldBe` quoteGrossPlacedPremium summary
      sumMoney (map marketShareBrokerage (quoteMarketShares summary)) `shouldBe` quoteBrokerage summary

  describe "a part-signed placement" $ do
    it "quotes on premium placed, not on the MRC premium" $ do
      let part = [mrc "M01" USD (placed 1000000 10 [("Lead Syndicate", 50)])]
          summary = unwrap (buildQuote (QuoteInput part [] RemunerationBrokerage (taxedIn "TX")))
      -- 50% of 1,000,000 placed; TX tax 4.85% = 24,250 and stamping 0.04% = 200.
      quoteGrossPlacedPremium summary `shouldBe` usd 500000
      quoteBrokerage summary `shouldBe` usd 50000
      quoteTotalTaxes summary `shouldBe` usd 24450
      quoteGrossTotalPayable summary `shouldBe` usd 524450

  describe "rounding" $ do
    it "rounds each tax line to the cent, then adds the rounded lines" $ do
      let odd' = [mrc "M01" USD (placed 12345 10 [("Lead Syndicate", 100)])]
          summary = unwrap (buildQuote (QuoteInput odd' [fee "Policy fee" 0 True] RemunerationBrokerage (taxedIn "FL")))
      -- 12,345 at 4.94% is 609.843, at 0.06% is 7.407.
      map taxLineAmount (maybe [] taxStatementLines (quoteTaxStatement summary)) `shouldBe` [Money 609.84, Money 7.41]
      quoteTotalTaxes summary `shouldBe` Money 617.25

    it "rounds a fee to the cent" $ do
      quoteFeeAmount (unwrap (mkQuoteFee "Policy fee" (Money 100.005) True)) `shouldBe` Money 100.01

  describe "refusing a quote" $ do
    it "needs at least one MRC" $ do
      buildQuote (QuoteInput [] [] RemunerationBrokerage NoSurplusLinesTax) `shouldSatisfy` isLeftWith QuoteHasNoMrcs

    it "refuses MRCs in different currencies, converting nothing" $ do
      let mixed = [mrc "M01" USD (placed 1000 10 [("A", 100)]), mrc "M02" CAD (placed 1000 10 [("A", 100)])]
      buildQuote (QuoteInput mixed [] RemunerationBrokerage NoSurplusLinesTax)
        `shouldSatisfy` isLeftWith (QuoteMixedCurrencies [USD, CAD])

    it "refuses a state that is not in the tax table" $ do
      buildQuote (QuoteInput mrcs [] RemunerationBrokerage (taxedIn "WA"))
        `shouldSatisfy` isLeftWith (QuoteTaxProblem (StateNotInTable (state "WA")))

    it "refuses a fee with no name or a negative amount" $ do
      mkQuoteFee " " (usd 1) True `shouldBe` Left QuoteFeeNameMissing
      mkQuoteFee "Policy fee" (usd (-1)) True `shouldBe` Left (QuoteFeeCannotBeNegative "Policy fee" (usd (-1)))

isLeftWith :: QuoteError -> Either QuoteError QuoteSummary -> Bool
isLeftWith expected result = case result of
  Left err -> err == expected
  Right _ -> False
