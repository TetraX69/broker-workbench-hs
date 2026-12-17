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
import Data.Time (Day, fromGregorian)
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
mrc name currency placement = mkQuoteMrc (MrcId name) currency placement

mrcs :: [QuoteMrc]
mrcs =
  [ mrc "SC-000036-P01-M01" USD (placed 1000000 10 [("Lead Syndicate", 60), ("Follow Co", 40)])
  , mrc "SC-000036-P01-M02" USD (placed 500000 20 [("Solo Insurer", 100)])
  ]

state :: Text -> StateCode
state code = unwrap (mkStateCode code)

-- | The policy inception date the tax schedule is chosen for.
inception :: Day
inception = fromGregorian 2026 1 1

-- | The tax table, with the insured based in the given state.
taxedIn :: Text -> TaxTreatment
taxedIn code = SurplusLinesTaxed defaultTaxTable (PlacementTaxState (state code) Nothing) inception

-- | A fee payable to the broker.
fee :: Text -> Integer -> Bool -> QuoteFee
fee name amount taxable = feeTo PayeeBroker name amount taxable

feeTo :: FeePayee -> Text -> Integer -> Bool -> QuoteFee
feeTo payee name amount taxable = unwrap (mkQuoteFee name (usd amount) taxable payee)

-- | A 5,000 taxable policy fee and a 2,000 inspection fee that is not taxable.
fees :: [QuoteFee]
fees = [fee "Policy fee" 5000 True, fee "Inspection fee" 2000 False]

quote :: Remuneration -> TaxTreatment -> [QuoteFee] -> QuoteSummary
quote remuneration treatment feeList =
  unwrap (buildQuote (mkQuoteInput mrcs feeList remuneration treatment))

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

    it "adds up: markets + MGA + taxes + broker fees + earnings = gross total" $ do
      quoteReconciles summary `shouldBe` True
      sumMoney [quoteNetPayableToMarkets summary, quoteNetPayableToMga summary, quoteTotalTaxes summary, quoteFeesToBroker summary, quoteBrokerEarnings summary]
        `shouldBe` quoteGrossTotalPayable summary

    it "files the tax in the state of filing" $ do
      fmap taxStatementState (quoteTaxStatement summary) `shouldBe` Just (state "FL")

  describe "the schedule in force at inception" $ do
    -- Florida's stamping fee goes from 0.06% to 0.10% on 1 July 2025.
    let newStamp = unwrap (mkTaxComponent "FSLSO stamping fee" KindStampingFee PremiumPlusFees (Percent 0.10))
        newTax = unwrap (mkTaxComponent "Florida surplus lines tax" KindSurplusLinesTax PremiumPlusFees (Percent 4.94))
        changeDay = fromGregorian 2025 7 1
        july2025 = unwrap (mkStateTaxRule (state "FL") changeDay Nothing [newTax, newStamp])
        table = setStateRule july2025 defaultTaxTable
        incepting day = SurplusLinesTaxed table (PlacementTaxState (state "FL") Nothing) day
        taxLines day = maybe [] taxStatementLines (quoteTaxStatement (quote RemunerationBrokerage (incepting day) []))

    it "gives a policy incepting the day before the change the old stamping fee" $ do
      -- 1,500,000 premium: 4.94% = 74,100.00; 0.06% = 900.00.
      map taxLineAmount (taxLines (fromGregorian 2025 6 30)) `shouldBe` [usd 74100, usd 900]

    it "gives a policy incepting on the change day the new stamping fee" $ do
      -- 0.10% of 1,500,000 = 1,500.00.
      map taxLineAmount (taxLines changeDay) `shouldBe` [usd 74100, usd 1500]
      map taxLineAmount (taxLines (fromGregorian 2026 1 1)) `shouldBe` [usd 74100, usd 1500]

    it "still reconciles to the cent on either schedule" $ do
      quoteReconciles (quote RemunerationBrokerage (incepting (fromGregorian 2025 6 30)) fees) `shouldBe` True
      quoteReconciles (quote RemunerationBrokerage (incepting changeDay) fees) `shouldBe` True

    it "records which schedule was used on the tax statement" $ do
      let statement day = quoteTaxStatement (quote RemunerationBrokerage (incepting day) [])
      fmap taxStatementScheduleEffectiveFrom (statement (fromGregorian 2025 6 30)) `shouldBe` Just (fromGregorian 2024 1 1)
      fmap taxStatementScheduleEffectiveFrom (statement changeDay) `shouldBe` Just changeDay
      fmap taxStatementApplicableDate (statement changeDay) `shouldBe` Just changeDay

    it "refuses an inception date before the state's earliest schedule, naming the state and date" $ do
      let early = fromGregorian 2023 12 31
      buildQuote (mkQuoteInput mrcs [] RemunerationBrokerage (incepting early))
        `shouldSatisfy` isLeftWith (QuoteTaxProblem (NoScheduleInForce (state "FL") early))

    it "does not ask an admitted placement for any date" $ do
      quoteTaxStatement (quote RemunerationBrokerage NoSurplusLinesTax []) `shouldBe` Nothing

  describe "the state of filing" $ do
    it "uses the override when the placement has one" $ do
      let treatment = SurplusLinesTaxed defaultTaxTable (PlacementTaxState (state "TX") (Just (state "FL"))) inception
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
        untaxed =
          ( mkQuoteInput mrcs fees (RemunerationFee (usd 25000)) (taxedIn "FL")
          )
            {quoteInputBrokerFeeTaxable = False}

    it "pays the markets the whole premium, and the insured pays the fee on top" $ do
      quoteBrokerEarnings summary `shouldBe` usd 25000
      quoteRemunerationFee summary `shouldBe` usd 25000
      quoteNetPayableToMarkets summary `shouldBe` usd 1500000

    it "puts the broker fee in the tax base by default" $ do
      -- Taxable fees: 5,000 policy fee + 25,000 broker fee = 30,000, so the base is 1,530,000.
      quoteTaxableFees summary `shouldBe` usd 30000
      map taxLineBase (maybe [] taxStatementLines (quoteTaxStatement summary)) `shouldBe` [usd 1530000, usd 1530000]
      map taxLineAmount (maybe [] taxStatementLines (quoteTaxStatement summary)) `shouldBe` [usd 75582, usd 918]
      quoteTotalTaxes summary `shouldBe` usd 76500
      -- 1,500,000 premium + 7,000 fees + 76,500 taxes + 25,000 broker fee.
      quoteGrossTotalPayable summary `shouldBe` usd 1608500

    it "leaves the broker fee out of the tax base when the flag is False" $ do
      let result = unwrap (buildQuote untaxed)
      quoteTaxableFees result `shouldBe` usd 5000
      quoteTotalTaxes result `shouldBe` usd 75250
      quoteGrossTotalPayable result `shouldBe` usd 1607250
      quoteReconciles result `shouldBe` True

    it "taxes the broker fee only on a Fee account" $ do
      let onBrokerage = unwrap (buildQuote (mkQuoteInput mrcs fees RemunerationBrokerage (taxedIn "FL")))
      quoteTaxableFees onBrokerage `shouldBe` usd 5000

    it "still adds up" $ do
      quoteReconciles summary `shouldBe` True

  describe "who a fee is payable to" $ do
    -- A broker policy fee of 5,000 (taxable), a carrier inspection fee of 2,000 (not taxable)
    -- and an MGA fee of 3,000 (taxable): 10,000 in all, 8,000 of it taxable.
    let mixedFees = [feeTo PayeeBroker "Policy fee" 5000 True, feeTo PayeeCarrier "Inspection fee" 2000 False, feeTo PayeeMga "MGA fee" 3000 True]
        summary = quote RemunerationBrokerage (taxedIn "FL") mixedFees

    it "splits the fees by payee" $ do
      quoteTotalFees summary `shouldBe` usd 10000
      quoteFeesToBroker summary `shouldBe` usd 5000
      quoteFeesToCarriers summary `shouldBe` usd 2000
      quoteFeesToMga summary `shouldBe` usd 3000

    it "taxes every taxable fee whoever it is payable to (1,508,000)" $ do
      quoteTaxableFees summary `shouldBe` usd 8000
      map taxLineAmount (maybe [] taxStatementLines (quoteTaxStatement summary)) `shouldBe` [Money 74495.20, Money 904.80]
      quoteTotalTaxes summary `shouldBe` usd 75400
      quoteGrossTotalPayable summary `shouldBe` usd 1585400

    it "sends carrier fees to the markets and MGA fees to the MGA, not to the broker" $ do
      quoteNetPremiumToMarkets summary `shouldBe` usd 1300000
      quoteNetPayableToMarkets summary `shouldBe` usd 1302000
      quoteNetPayableToMga summary `shouldBe` usd 3000
      quoteBrokerEarnings summary `shouldBe` usd 200000

    it "does not inflate broker earnings with carrier or MGA fees" $ do
      let allBroker = quote RemunerationBrokerage (taxedIn "FL") [feeTo PayeeBroker "All fees" 10000 True]
      quoteBrokerEarnings allBroker `shouldBe` quoteBrokerEarnings summary
      quoteFeesToBroker allBroker `shouldBe` usd 10000

    it "adds up: markets + MGA + taxes + broker fees + earnings = gross total" $ do
      -- 1,302,000 + 3,000 + 75,400 + 5,000 + 200,000
      quoteReconciles summary `shouldBe` True
      sumMoney [quoteNetPayableToMarkets summary, quoteNetPayableToMga summary, quoteTotalTaxes summary, quoteFeesToBroker summary, quoteBrokerEarnings summary]
        `shouldBe` quoteGrossTotalPayable summary

    it "adds up on a Fee account and on capped brokerage too" $ do
      quoteReconciles (quote (RemunerationFee (usd 25000)) (taxedIn "FL") mixedFees) `shouldBe` True
      quoteReconciles (quote (RemunerationCapped (usd 150000)) (taxedIn "FL") mixedFees) `shouldBe` True

    it "names the payees" $ do
      map feePayeeLabel [PayeeBroker, PayeeCarrier, PayeeMga] `shouldBe` ["Broker", "Carrier", "MGA"]
      map quoteFeePayee mixedFees `shouldBe` [PayeeBroker, PayeeCarrier, PayeeMga]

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
          summary = unwrap (buildQuote (mkQuoteInput shared [] RemunerationBrokerage NoSurplusLinesTax))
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
          summary = unwrap (buildQuote (mkQuoteInput part [] RemunerationBrokerage (taxedIn "TX")))
      -- 50% of 1,000,000 placed; TX tax 4.85% = 24,250 and stamping 0.04% = 200.
      quoteGrossPlacedPremium summary `shouldBe` usd 500000
      quoteBrokerage summary `shouldBe` usd 50000
      quoteTotalTaxes summary `shouldBe` usd 24450
      quoteGrossTotalPayable summary `shouldBe` usd 524450

  describe "rounding" $ do
    it "rounds each tax line to the cent, then adds the rounded lines" $ do
      let odd' = [mrc "M01" USD (placed 12345 10 [("Lead Syndicate", 100)])]
          summary = unwrap (buildQuote (mkQuoteInput odd' [fee "Policy fee" 0 True] RemunerationBrokerage (taxedIn "FL")))
      -- 12,345 at 4.94% is 609.843, at 0.06% is 7.407.
      map taxLineAmount (maybe [] taxStatementLines (quoteTaxStatement summary)) `shouldBe` [Money 609.84, Money 7.41]
      quoteTotalTaxes summary `shouldBe` Money 617.25

    it "rounds a fee to the cent" $ do
      quoteFeeAmount (unwrap (mkQuoteFee "Policy fee" (Money 100.005) True PayeeBroker)) `shouldBe` Money 100.01

  describe "refusing a quote" $ do
    it "needs at least one MRC" $ do
      buildQuote (mkQuoteInput [] [] RemunerationBrokerage NoSurplusLinesTax) `shouldSatisfy` isLeftWith QuoteHasNoMrcs

    it "refuses MRCs in different currencies, converting nothing" $ do
      let mixed = [mrc "M01" USD (placed 1000 10 [("A", 100)]), mrc "M02" CAD (placed 1000 10 [("A", 100)])]
      buildQuote (mkQuoteInput mixed [] RemunerationBrokerage NoSurplusLinesTax)
        `shouldSatisfy` isLeftWith (QuoteMixedCurrencies [USD, CAD])

    it "refuses a state that is not in the tax table" $ do
      buildQuote (mkQuoteInput mrcs [] RemunerationBrokerage (taxedIn "WA"))
        `shouldSatisfy` isLeftWith (QuoteTaxProblem (StateNotInTable (state "WA")))

    it "refuses a fee with no name or a negative amount" $ do
      mkQuoteFee " " (usd 1) True PayeeBroker `shouldBe` Left QuoteFeeNameMissing
      mkQuoteFee "Policy fee" (usd (-1)) True PayeeBroker `shouldBe` Left (QuoteFeeCannotBeNegative "Policy fee" (usd (-1)))

isLeftWith :: QuoteError -> Either QuoteError QuoteSummary -> Bool
isLeftWith expected result = case result of
  Left err -> err == expected
  Right _ -> False
