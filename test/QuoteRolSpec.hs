{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the effective limit and rate on line on the quote and invoice.
-- Every figure is worked by hand.
--
-- > M01  20% Quota Share across 50,000,000   premium 200,000 at 100%   one line signed 100%
-- > M02  Excess 25,000,000 xs 25,000,000      premium 1,000,000 at 100%  signed 60%
--
-- M01 participates in 10,000,000, so its rate on line is 200,000 / 10,000,000
-- = 2.0000% (not 0.4000% on the whole band). M02 is 1,000,000 / 25,000,000
-- = 4.0000%, and signing only 60% does not change it: rate on line is worked
-- on the 100% premium.
module QuoteRolSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
import InvoiceFixtures (headerFor, usd)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Pricing
import Workbench.QuoteTotal
import Workbench.Render.Invoice

-- | Price an MRC at the given signed lines (market, share).
placedAt :: Integer -> Integer -> [(Text, Integer)] -> MrcPlacement
placedAt premium brokerage shares =
  let terms = unwrap (mkMrcTerms (usd premium) (Percent (fromInteger brokerage)))
      line (market, share) =
        let written = Percent (fromInteger share)
         in unwrap (setSignedShare False written (unwrap (mkLine market LeadLine written)))
   in placeMrc terms (map line shares)

quotaShare20 :: Layer
quotaShare20 = unwrap (mkLayer QuotaShare (usd 50000000) (usd 0) >>= setLayerSliceShare (Percent 20))

excess25 :: Layer
excess25 = unwrap (mkLayer ExcessOfLoss (usd 25000000) (usd 25000000))

m01 :: MrcId
m01 = MrcId "SC-000036-P01-M01"

m02 :: MrcId
m02 = MrcId "SC-000036-P01-M02"

mrcQuota :: QuoteMrc
mrcQuota = withMrcLayer quotaShare20 (mkQuoteMrc m01 USD (placedAt 200000 10 [("Lead Syndicate", 100)]))

mrcExcess :: QuoteMrc
mrcExcess = withMrcLayer excess25 (mkQuoteMrc m02 USD (placedAt 1000000 20 [("Solo Insurer", 60)]))

mrcBare :: QuoteMrc
mrcBare = mkQuoteMrc m02 USD (placedAt 1000000 20 [("Solo Insurer", 100)])

quoteOf :: [QuoteMrc] -> QuoteSummary
quoteOf mrcs = unwrap (buildQuote (mkQuoteInput mrcs [] RemunerationBrokerage NoSurplusLinesTax))

figuresOf :: MrcId -> QuoteSummary -> Maybe MrcLayerFigures
figuresOf mrcId summary =
  case [figure | figure <- quoteMrcLayerFigures summary, mrcFiguresMrc figure == mrcId] of
    (found : _) -> Just found
    [] -> Nothing

invoiceOf :: QuoteSummary -> Bool -> InvoiceInput
invoiceOf summary internal =
  unwrap (mkInvoiceInput (headerFor "Wrenfield Solar Holdings LLC" RemunerationBrokerage) summary Nothing internal)

has :: Text -> Text -> Bool
has needle haystack = needle `T.isInfixOf` haystack

spec :: Spec
spec = do
  describe "effective limit and rate on line in the quote" $ do
    let summary = quoteOf [mrcQuota, mrcExcess]

    it "puts the 20% Quota Share at 10,000,000 and 2.0000%" $ do
      fmap mrcFiguresEffectiveLimit (figuresOf m01 summary) `shouldBe` Just (Just (usd 10000000))
      fmap mrcFiguresRateOnLine (figuresOf m01 summary) `shouldBe` Just (Just (Percent 2))

    it "puts the excess layer at its whole limit and 4.0000%" $ do
      fmap mrcFiguresEffectiveLimit (figuresOf m02 summary) `shouldBe` Just (Just (usd 25000000))
      fmap mrcFiguresRateOnLine (figuresOf m02 summary) `shouldBe` Just (Just (Percent 4))

    it "works the rate on the 100% premium, not the premium placed" $ do
      -- M02 is signed 60%: 600,000 placed, but 1,000,000 over 25,000,000 is still 4%.
      lookup m02 (quoteMrcPremiums summary) `shouldBe` Just (usd 600000)
      fmap mrcFiguresRateOnLine (figuresOf m02 summary) `shouldBe` Just (Just (Percent 4))

    it "keeps one set of figures per MRC, in the order given" $ do
      map mrcFiguresMrc (quoteMrcLayerFigures summary) `shouldBe` [m01, m02]

    it "rounds the rate to four places" $ do
      -- 123,456 over 25,000,000 is 0.493824%, which is 0.4938%.
      let odd' = withMrcLayer excess25 (mkQuoteMrc m02 USD (placedAt 123456 10 [("Solo Insurer", 100)]))
      fmap mrcFiguresRateOnLine (figuresOf m02 (quoteOf [odd'])) `shouldBe` Just (Just (Percent 0.4938))

    it "rounds the rate half away from zero at the fourth place" $ do
      -- A premium of 1.00 over a limit of 3,200 is 0.03125% exactly, so the
      -- fifth place is a clean half: away from zero is 0.0313 (half to even would give 0.0312).
      let tiny = unwrap (mkLayer ExcessOfLoss (usd 3200) (usd 3200))
          mrc = withMrcLayer tiny (mkQuoteMrc m02 USD (placedAt 1 10 [("Solo Insurer", 100)]))
      fmap mrcFiguresRateOnLine (figuresOf m02 (quoteOf [mrc])) `shouldBe` Just (Just (Percent 0.0313))

    it "leaves the limit and rate out for an MRC with no layer" $ do
      let bare = quoteOf [mrcBare]
      figuresOf m02 bare `shouldBe` Just (MrcLayerFigures m02 Nothing Nothing)

    it "follows a change of slice share" $ do
      -- 30% of 50,000,000 is 15,000,000; 200,000 over that is 1.3333%.
      let layer30 = unwrap (mkLayer QuotaShare (usd 50000000) (usd 0) >>= setLayerSliceShare (Percent 30))
          mrc = withMrcLayer layer30 (mkQuoteMrc m01 USD (placedAt 200000 10 [("Lead Syndicate", 100)]))
          figures = figuresOf m01 (quoteOf [mrc])
      fmap mrcFiguresEffectiveLimit figures `shouldBe` Just (Just (usd 15000000))
      fmap mrcFiguresRateOnLine figures `shouldBe` Just (Just (Percent 1.3333))

    it "does not change any other figure on the quote" $ do
      let plain = quoteOf [mkQuoteMrc m01 USD (placedAt 200000 10 [("Lead Syndicate", 100)]), mrcBare']
          mrcBare' = mkQuoteMrc m02 USD (placedAt 1000000 20 [("Solo Insurer", 60)])
          layered = quoteOf [mrcQuota, mrcExcess]
      quoteGrossPlacedPremium layered `shouldBe` quoteGrossPlacedPremium plain
      quoteGrossTotalPayable layered `shouldBe` quoteGrossTotalPayable plain
      quoteBrokerEarnings layered `shouldBe` quoteBrokerEarnings plain

  describe "the MRC table in Markdown" $ do
    let summary = quoteOf [mrcQuota, mrcExcess]
        clientText = renderQuoteInvoiceMarkdown (invoiceOf summary False)
        internalText = renderQuoteInvoiceMarkdown (invoiceOf summary True)

    it "has the four columns" $ do
      clientText `shouldSatisfy` has "| MRC | Effective limit | Rate on line | Premium placed |"
      clientText `shouldSatisfy` has "| --- | ---: | ---: | ---: |"

    it "shows each MRC's effective limit, rate on line to four places, and premium placed" $ do
      clientText `shouldSatisfy` has "| SC-000036-P01-M01 | $10,000,000.00 | 2.0000% | $200,000.00 |"
      clientText `shouldSatisfy` has "| SC-000036-P01-M02 | $25,000,000.00 | 4.0000% | $600,000.00 |"

    it "keeps the gross placed premium on the total row" $ do
      clientText `shouldSatisfy` has "| **Gross placed premium** |  |  | **$800,000.00** |"

    it "shows the same table on the internal statement" $ do
      internalText `shouldSatisfy` has "| SC-000036-P01-M01 | $10,000,000.00 | 2.0000% | $200,000.00 |"
      internalText `shouldSatisfy` has "| SC-000036-P01-M02 | $25,000,000.00 | 4.0000% | $600,000.00 |"

    it "does not put brokerage on the client's copy" $ do
      -- Brokerage is 20,000 on M01 and 120,000 on M02: 140,000 in all.
      clientText `shouldNotSatisfy` has "140,000"
      clientText `shouldNotSatisfy` has "20,000.00"
      clientText `shouldNotSatisfy` has "120,000.00"

    it "shows a dash for an MRC with no layer, beside one that has a layer" $ do
      let mixed = renderQuoteInvoiceMarkdown (invoiceOf (quoteOf [mrcQuota, mrcBare]) False)
      mixed `shouldSatisfy` has "| SC-000036-P01-M01 | $10,000,000.00 | 2.0000% | $200,000.00 |"
      mixed `shouldSatisfy` has "| SC-000036-P01-M02 | - | - | $1,000,000.00 |"

    it "keeps the plain two-column table when no MRC has a layer" $ do
      let plain = renderQuoteInvoiceMarkdown (invoiceOf (quoteOf [mrcBare]) False)
      plain `shouldSatisfy` has "| MRC | Premium placed |"
      plain `shouldNotSatisfy` has "Rate on line"

  describe "the MRC table in HTML" $ do
    let summary = quoteOf [mrcQuota, mrcExcess]
        clientHtml = renderQuoteInvoiceHtml (invoiceOf summary False)
        internalHtml = renderQuoteInvoiceHtml (invoiceOf summary True)

    it "has the effective limit and rate on line columns" $ do
      clientHtml `shouldSatisfy` has "Effective limit"
      clientHtml `shouldSatisfy` has "Rate on line"
      internalHtml `shouldSatisfy` has "Effective limit"

    it "shows the figures for each MRC" $ do
      clientHtml `shouldSatisfy` has "$10,000,000.00"
      clientHtml `shouldSatisfy` has "2.0000%"
      clientHtml `shouldSatisfy` has "4.0000%"
      clientHtml `shouldSatisfy` has "$25,000,000.00"

    it "does not put brokerage on the client's copy" $ do
      clientHtml `shouldNotSatisfy` has "140,000"
