{-# LANGUAGE OverloadedStrings #-}

-- | Tests for per-carrier net payable. Every figure is worked by hand on
-- the placement below.
--
-- > M01  premium 1,000,000  brokerage 10%   Lead Syndicate 60%, Follow Co 40%
-- > M02  premium   500,000  brokerage 20%   Solo Insurer 100%
--
-- Gross share and brokerage by market:
--
-- > Lead Syndicate   600,000   60,000
-- > Follow Co        400,000   40,000
-- > Solo Insurer     500,000  100,000   (total brokerage 200,000)
module CarrierNetSpec (spec) where

import Data.Text (Text)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Line
import Workbench.Money
import Workbench.Pricing
import Workbench.QuoteTotal

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

placed :: Integer -> Integer -> [(Text, Integer)] -> MrcPlacement
placed premium brokerage shares =
  let terms = unwrap (mkMrcTerms (usd premium) (Percent (fromInteger brokerage)))
      line (market, share) =
        let written = Percent (fromInteger share)
         in unwrap (setSignedShare False written (unwrap (mkLine market LeadLine written)))
   in placeMrc terms (map line shares)

mrcsOf :: [(Text, MrcPlacement)] -> [QuoteMrc]
mrcsOf named = [mkQuoteMrc (MrcId name) USD placement | (name, placement) <- named]

standardMrcs :: [QuoteMrc]
standardMrcs =
  mrcsOf
    [ ("M01", placed 1000000 10 [("Lead Syndicate", 60), ("Follow Co", 40)])
    , ("M02", placed 500000 20 [("Solo Insurer", 100)])
    ]

feeTo :: FeePayee -> Text -> Money -> QuoteFee
feeTo payee name amount = unwrap (mkQuoteFee name amount False payee)

quoteOf :: [QuoteMrc] -> Remuneration -> [QuoteFee] -> QuoteSummary
quoteOf mrcs remuneration fees =
  unwrap (buildQuote (mkQuoteInput mrcs fees remuneration NoSurplusLinesTax))

netsOf :: QuoteSummary -> [(Text, Money)]
netsOf summary = [(carrierNetMarket net, carrierNetPayable net) | net <- quoteCarrierNets summary]

keptOf :: QuoteSummary -> [(Text, Money)]
keptOf summary = [(carrierNetMarket net, carrierNetBrokerageKept net) | net <- quoteCarrierNets summary]

spec :: Spec
spec = do
  describe "a brokerage account" $ do
    let summary = quoteOf standardMrcs RemunerationBrokerage []

    it "takes each market's own brokerage off its gross share" $ do
      netsOf summary
        `shouldBe` [("Lead Syndicate", usd 540000), ("Follow Co", usd 360000), ("Solo Insurer", usd 400000)]

    it "shows the gross share, the brokerage kept and the net premium apart" $ do
      let lead = head' (quoteCarrierNets summary)
      carrierNetGrossPremium lead `shouldBe` usd 600000
      carrierNetUncappedBrokerage lead `shouldBe` usd 60000
      carrierNetBrokerageKept lead `shouldBe` usd 60000
      carrierNetPremium lead `shouldBe` usd 540000
      carrierNetAttributedFees lead `shouldBe` usd 0

    it "adds up to the net payable to markets" $ do
      quoteNetPayableToMarkets summary `shouldBe` usd 1300000
      quoteReconciles summary `shouldBe` True

  describe "a fee account" $ do
    let summary = quoteOf standardMrcs (RemunerationFee (usd 25000)) []

    it "pays every market its whole gross share" $ do
      netsOf summary
        `shouldBe` [("Lead Syndicate", usd 600000), ("Follow Co", usd 400000), ("Solo Insurer", usd 500000)]
      map snd (keptOf summary) `shouldBe` [usd 0, usd 0, usd 0]

    it "still shows the brokerage that would have applied" $ do
      map carrierNetUncappedBrokerage (quoteCarrierNets summary) `shouldBe` [usd 60000, usd 40000, usd 100000]

    it "adds up to the net payable to markets" $ do
      quoteNetPayableToMarkets summary `shouldBe` usd 1500000
      quoteReconciles summary `shouldBe` True

  describe "a capped account within the cap" $ do
    let summary = quoteOf standardMrcs (RemunerationCapped (usd 250000)) []

    it "keeps each market's own brokerage" $ do
      keptOf summary `shouldBe` [("Lead Syndicate", usd 60000), ("Follow Co", usd 40000), ("Solo Insurer", usd 100000)]
      quoteReconciles summary `shouldBe` True

    it "treats a cap equal to the brokerage as within the cap" $ do
      let exact = quoteOf standardMrcs (RemunerationCapped (usd 200000)) []
      keptOf exact `shouldBe` [("Lead Syndicate", usd 60000), ("Follow Co", usd 40000), ("Solo Insurer", usd 100000)]

  describe "a capped account over the cap" $ do
    -- Brokerage 200,000 against a cap of 150,000: shared 60:40:100, so
    -- 45,000, 30,000 and 75,000.
    let summary = quoteOf standardMrcs (RemunerationCapped (usd 150000)) []

    it "shares the cap out in proportion to each market's brokerage" $ do
      keptOf summary `shouldBe` [("Lead Syndicate", usd 45000), ("Follow Co", usd 30000), ("Solo Insurer", usd 75000)]

    it "pays each market its gross share less its part of the cap" $ do
      netsOf summary
        `shouldBe` [("Lead Syndicate", usd 555000), ("Follow Co", usd 370000), ("Solo Insurer", usd 425000)]

    it "keeps the excess brokerage with the markets" $ do
      quoteBrokerEarnings summary `shouldBe` usd 150000
      quoteNetPayableToMarkets summary `shouldBe` usd 1350000
      quoteReconciles summary `shouldBe` True

    it "gives the odd cent to the market with the most brokerage" $ do
      -- Three markets at 30% each: brokerage 30,000 each. A cap of 100.00
      -- shares as 33.34, 33.33, 33.33 (the first of the equal markets takes the cent).
      let threeWay = mrcsOf [("M01", placed 1000000 10 [("Alpha", 30), ("Beta", 30), ("Gamma", 30)])]
          capped = quoteOf threeWay (RemunerationCapped (usd 100)) []
      keptOf capped `shouldBe` [("Alpha", Money 33.34), ("Beta", Money 33.33), ("Gamma", Money 33.33)]
      sumMoney (map snd (keptOf capped)) `shouldBe` usd 100
      quoteReconciles capped `shouldBe` True

    it "holds a cap with fractions of a cent to the cent" $ do
      let capped = quoteOf standardMrcs (RemunerationCapped (Money 150000.004)) []
      sumMoney (map snd (keptOf capped)) `shouldBe` usd 150000
      quoteBrokerEarnings capped `shouldBe` quoteBrokerEarnings summary

  describe "a market with lines on two MRCs" $ do
    it "adds its lines together before taking brokerage off" $ do
      let twoMrcs =
            mrcsOf
              [ ("M01", placed 1000000 10 [("Lead Syndicate", 50), ("Follow Co", 50)])
              , ("M02", placed 1000000 20 [("Lead Syndicate", 50), ("Solo Insurer", 50)])
              ]
          summary = quoteOf twoMrcs RemunerationBrokerage []
      -- Lead: 500,000 + 500,000 gross, 50,000 + 100,000 brokerage.
      netsOf summary
        `shouldBe` [("Lead Syndicate", usd 850000), ("Follow Co", usd 450000), ("Solo Insurer", usd 400000)]
      quoteReconciles summary `shouldBe` True

  describe "carrier fees" $ do
    let named = feeTo (PayeeCarrierMarket "Follow Co") "Inspection fee" (usd 2000)
        pooled = feeTo PayeeCarrier "Carrier admin fee" (usd 1000)
        summary = quoteOf standardMrcs RemunerationBrokerage [named, pooled]

    it "adds a fee that names a market to that market's net payable" $ do
      netsOf summary
        `shouldBe` [("Lead Syndicate", usd 540000), ("Follow Co", usd 362000), ("Solo Insurer", usd 400000)]
      map carrierNetAttributedFees (quoteCarrierNets summary) `shouldBe` [usd 0, usd 2000, usd 0]

    it "keeps a fee that names nobody in the unattributed pool" $ do
      quoteUnattributedCarrierFees summary `shouldBe` usd 1000

    it "adds the pool to the markets' total" $ do
      quoteFeesToCarriers summary `shouldBe` usd 3000
      quoteNetPayableToMarkets summary `shouldBe` usd 1303000

    it "reconciles: each market's net payable plus the pool is the total to markets" $ do
      sumMoney (map carrierNetPayable (quoteCarrierNets summary)) `shouldBe` usd 1302000
      addMoney (sumMoney (map carrierNetPayable (quoteCarrierNets summary))) (quoteUnattributedCarrierFees summary)
        `shouldBe` quoteNetPayableToMarkets summary
      quoteReconciles summary `shouldBe` True

    it "adds up several fees for one market" $ do
      let second = feeTo (PayeeCarrierMarket "Follow Co") "Policy fee" (usd 500)
          both = quoteOf standardMrcs RemunerationBrokerage [named, second]
      map carrierNetAttributedFees (quoteCarrierNets both) `shouldBe` [usd 0, usd 2500, usd 0]

    it "does not count a carrier fee as broker earnings" $ do
      quoteBrokerEarnings summary `shouldBe` usd 200000

    it "works on a fee account and on capped brokerage" $ do
      let onFee = quoteOf standardMrcs (RemunerationFee (usd 25000)) [named, pooled]
          onCap = quoteOf standardMrcs (RemunerationCapped (usd 150000)) [named, pooled]
      lookup "Follow Co" (netsOf onFee) `shouldBe` Just (usd 402000)
      lookup "Follow Co" (netsOf onCap) `shouldBe` Just (usd 372000)
      quoteReconciles onFee `shouldBe` True
      quoteReconciles onCap `shouldBe` True

    it "treats a carrier fee as a carrier fee whether or not it names a market" $ do
      map (isCarrierPayee . quoteFeePayee) [named, pooled] `shouldBe` [True, True]
      map (feePayeeLabel . quoteFeePayee) [named, pooled] `shouldBe` ["Carrier", "Carrier"]

    it "matches the market name without regard to case or end spaces" $ do
      let lower = feeTo (PayeeCarrierMarket "follow co") "Inspection fee" (usd 2000)
          shouting = feeTo (PayeeCarrierMarket "  FOLLOW CO ") "Policy fee" (usd 500)
          both = quoteOf standardMrcs RemunerationBrokerage [lower, shouting]
      map carrierNetAttributedFees (quoteCarrierNets both) `shouldBe` [usd 0, usd 2500, usd 0]
      lookup "Follow Co" (netsOf both) `shouldBe` Just (usd 362500)
      quoteReconciles both `shouldBe` True

    it "keeps the fee's market name as typed, apart from end spaces" $ do
      quoteFeePayee (feeTo (PayeeCarrierMarket "  follow co ") "Inspection fee" (usd 1)) `shouldBe` PayeeCarrierMarket "follow co"

    it "still refuses a market that is not on the quote, whatever the case" $ do
      let ghost = feeTo (PayeeCarrierMarket "ghost re") "Inspection fee" (usd 2000)
      buildQuote (mkQuoteInput standardMrcs [ghost] RemunerationBrokerage NoSurplusLinesTax)
        `shouldBe` Left (QuoteFeeMarketNotOnQuote "Inspection fee" "ghost re")

    it "counts a fee once when two markets differ only by case" $ do
      let twins = mrcsOf [("M01", placed 1000000 10 [("Follow Co", 50), ("follow co", 50)])]
          fee' = feeTo (PayeeCarrierMarket "FOLLOW CO") "Inspection fee" (usd 1000)
          twinQuote = quoteOf twins RemunerationBrokerage [fee']
      map carrierNetAttributedFees (quoteCarrierNets twinQuote) `shouldBe` [usd 1000, usd 0]
      quoteReconciles twinQuote `shouldBe` True

    it "strips spaces from the market name" $ do
      let padded = feeTo (PayeeCarrierMarket "  Follow Co ") "Inspection fee" (usd 2000)
      quoteFeePayee padded `shouldBe` PayeeCarrierMarket "Follow Co"

  describe "refusals" $ do
    it "refuses a fee that names a blank market" $ do
      mkQuoteFee "Inspection fee" (usd 1) False (PayeeCarrierMarket "  ")
        `shouldBe` Left (QuoteFeeMarketNameMissing "Inspection fee")

    it "refuses a fee that names a market with no signed line on the quote" $ do
      let ghost = feeTo (PayeeCarrierMarket "Ghost Re") "Inspection fee" (usd 2000)
      buildQuote (mkQuoteInput standardMrcs [ghost] RemunerationBrokerage NoSurplusLinesTax)
        `shouldSatisfy` isNotOnQuote

  describe "the reconciliation on every scenario" $ do
    it "adds up on every remuneration type, with and without fees" $ do
      let named = feeTo (PayeeCarrierMarket "Solo Insurer") "Inspection fee" (Money 1234.56)
          pooled = feeTo PayeeCarrier "Admin fee" (Money 99.99)
          scenarios =
            [ quoteOf standardMrcs remuneration feeList
            | remuneration <- [RemunerationBrokerage, RemunerationFee (usd 25000), RemunerationCapped (usd 150000), RemunerationCapped (usd 10), RemunerationCapped (usd 0)]
            , feeList <- [[], [named], [pooled], [named, pooled]]
            ]
      map quoteReconciles scenarios `shouldBe` replicate 20 True

  describe "the reconciliation check itself" $ do
    let summary = quoteOf standardMrcs RemunerationBrokerage [feeTo PayeeCarrier "Admin fee" (usd 1000)]

    it "notices a market's net payable that has gone wrong by a cent" $ do
      quoteReconciles summary `shouldBe` True
      case quoteCarrierNets summary of
        [] -> expectationFailure "test set-up: no carrier nets"
        first : rest -> do
          let wrong = first {carrierNetPayable = addMoney (carrierNetPayable first) (Money 0.01)}
          quoteReconciles (summary {quoteCarrierNets = wrong : rest}) `shouldBe` False

    it "notices an unattributed pool that has gone wrong" $ do
      quoteReconciles (summary {quoteUnattributedCarrierFees = usd 0}) `shouldBe` False

head' :: [CarrierNet] -> CarrierNet
head' nets =
  case nets of
    first : _ -> first
    [] -> error "test set-up: no carrier nets"

isNotOnQuote :: Either QuoteError QuoteSummary -> Bool
isNotOnQuote result =
  case result of
    Left (QuoteFeeMarketNotOnQuote "Inspection fee" "Ghost Re") -> True
    _ -> False
