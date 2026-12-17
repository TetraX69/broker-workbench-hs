{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the invoice and quote sheet renderers. Figures are worked by
-- hand on the placement in "InvoiceFixtures".
module InvoiceSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (fromGregorian)
import InvoiceFixtures
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Money
import Workbench.Pricing
import Workbench.Pricing.Renewal
import Workbench.QuoteTotal
import Workbench.Render.Invoice
import Workbench.Tax

brokerageQuote :: QuoteSummary
brokerageQuote = quoteWith USD RemunerationBrokerage mixedFees floridaTreatment

clientInput :: InvoiceInput
clientInput = inputFor "Wrenfield Solar Holdings LLC" RemunerationBrokerage brokerageQuote False

internalInput :: InvoiceInput
internalInput = inputFor "Wrenfield Solar Holdings LLC" RemunerationBrokerage brokerageQuote True

-- | The client's copy with a renewal comparison added.
clientWithRenewal :: Maybe RenewalComparison -> InvoiceInput
clientWithRenewal renewal =
  unwrap (mkInvoiceInput (invoiceInputHeader clientInput) (invoiceInputQuote clientInput) renewal False)

contains :: Text -> Text -> Bool
contains needle haystack = T.isInfixOf needle haystack

-- | The client's copy, line by line.
clientGolden :: Text
clientGolden =
  T.unlines
    [ "# Quote and invoice"
    , ""
    , "## Placement"
    , ""
    , "- Client ID: SC-000036"
    , "- Placement ID: SC-000036-P01"
    , "- Insured: Wrenfield Solar Holdings LLC"
    , "- State of filing (NRRA home state): FL"
    , "- Policy period: 2026-01-01 to 2026-12-31"
    , "- Currency: USD"
    , "- Remuneration basis: Brokerage"
    , ""
    , "## Premium by MRC"
    , ""
    , "| MRC | Premium placed |"
    , "| --- | ---: |"
    , "| SC-000036-P01-M01 | $1,000,000.00 |"
    , "| SC-000036-P01-M02 | $500,000.00 |"
    , "| **Gross placed premium** | **$1,500,000.00** |"
    , ""
    , "## Fees"
    , ""
    , "| Fee | Payable to | In tax base | Amount |"
    , "| --- | --- | --- | ---: |"
    , "| Policy fee | Broker | Yes | $5,000.00 |"
    , "| Inspection fee | Carrier | No | $2,000.00 |"
    , "| MGA fee | MGA | Yes | $3,000.00 |"
    , "| **Total fees** |  |  | **$10,000.00** |"
    , ""
    , "## Surplus lines taxes and stamping fees"
    , ""
    , "| Item | Worked on | Taxable base | Rate | Amount |"
    , "| --- | --- | ---: | ---: | ---: |"
    , "| Florida surplus lines tax | Premium plus taxable fees | $1,508,000.00 | 4.94% | $74,495.20 |"
    , "| FSLSO stamping fee | Premium plus taxable fees | $1,508,000.00 | 0.06% | $904.80 |"
    , "| **Total taxes and stamping fees** |  |  |  | **$75,400.00** |"
    , ""
    , "_Rates are from the FL schedule in force from 2024-01-01, applied as at 2026-01-01._"
    , ""
    , "## Amount payable by the insured"
    , ""
    , "| Item | Amount |"
    , "| --- | ---: |"
    , "| Gross placed premium | $1,500,000.00 |"
    , "| Fees | $10,000.00 |"
    , "| Surplus lines taxes and stamping fees | $75,400.00 |"
    , ""
    , "**Gross total payable by insured: $1,585,400.00**"
    , ""
    ]

-- | An expiring placement of 1,000,000 on 100,000,000 TIV, renewing at
-- 125,000,000 TIV. The flat-rate premium is 1,250,000.
comparisonOf :: Integer -> Maybe Money -> RenewalComparison
comparisonOf renewalPremiumAmount target =
  let expiring = unwrap (mkExpiringTerms USD (usd 100000000) (usd 1000000))
      renewal = unwrap (mkRenewalTerms USD (usd 125000000) (usd renewalPremiumAmount))
   in RenewalComparison (unwrap (analyseRenewal expiring renewal)) target

spec :: Spec
spec = do
  describe "formatting money" $ do
    it "puts the symbol, thousand separators and two decimals" $ do
      formatMoney USD (usd 1500000) `shouldBe` "$1,500,000.00"
      formatMoney GBP (Money 1234.5) `shouldBe` "£1,234.50"
      formatMoney EUR (Money 0.05) `shouldBe` "€0.05"
      formatMoney USD (Money 1234567890.12) `shouldBe` "$1,234,567,890.12"

    it "separates only where there are four or more digits" $ do
      formatMoney USD (usd 999) `shouldBe` "$999.00"
      formatMoney USD (usd 1000) `shouldBe` "$1,000.00"
      formatMoney USD (usd 100000) `shouldBe` "$100,000.00"
      formatMoney USD (usd 1000000) `shouldBe` "$1,000,000.00"

    it "shows nil without a sign and negatives with a minus" $ do
      formatMoney USD (usd 0) `shouldBe` "$0.00"
      formatMoney USD (usd (-1000)) `shouldBe` "-$1,000.00"
      formatMoney USD (Money (-0.004)) `shouldBe` "$0.00"

    it "rounds to the cent, halves away from zero" $ do
      formatMoney USD (Money 2.005) `shouldBe` "$2.01"
      formatMoney USD (Money (-2.005)) `shouldBe` "-$2.01"

    it "names the other currencies" $ do
      map currencySymbol [CAD, AUD, NZD, SGD, HKD, JPY, CHF] `shouldBe` ["CA$", "A$", "NZ$", "S$", "HK$", "¥", "CHF "]

    it "shows a plus on a positive change" $ do
      formatSignedMoney USD (usd 250000) `shouldBe` "+$250,000.00"
      formatSignedMoney USD (usd (-187500)) `shouldBe` "-$187,500.00"
      formatSignedMoney USD (usd 0) `shouldBe` "$0.00"
      formatSignedPercent (Percent 11.4286) `shouldBe` "+11.4286%"
      formatSignedPercent (Percent (-5.0246)) `shouldBe` "-5.0246%"
      formatSignedPercent (Percent 0) `shouldBe` "0%"

  describe "escaping" $ do
    it "escapes the characters that break HTML" $ do
      escapeHtml "Tom & Jerry <b>\"Co\"</b> it's" `shouldBe` "Tom &amp; Jerry &lt;b&gt;&quot;Co&quot;&lt;/b&gt; it&#39;s"

    it "escapes the ampersand first, so nothing is escaped twice" $ do
      escapeHtml "&lt;" `shouldBe` "&amp;lt;"

    it "escapes what Markdown acts on" $ do
      escapeMarkdown "a|b *c* _d_ `e` [f] <g> \\" `shouldBe` "a\\|b \\*c\\* \\_d\\_ \\`e\\` \\[f\\] &lt;g&gt; \\\\"
      escapeMarkdown "two\nlines" `shouldBe` "two lines"

  describe "the client invoice in Markdown" $ do
    it "matches the golden copy, line by line" $ do
      renderQuoteInvoiceMarkdown clientInput `shouldBe` clientGolden

    it "does not show the broker's earnings or the market remittance" $ do
      let text = renderQuoteInvoiceMarkdown clientInput
      text `shouldSatisfy` (not . contains "Broker earnings")
      text `shouldSatisfy` (not . contains "Net payable")
      text `shouldSatisfy` (not . contains "remittance")
      text `shouldSatisfy` (not . contains "INTERNAL")
      text `shouldSatisfy` (not . contains "$200,000.00")
      text `shouldSatisfy` (not . contains "$1,302,000.00")

    it "does not reveal the cap on capped brokerage or the amount of a fee" $ do
      let capped = quoteWith USD (RemunerationCapped (usd 150000)) mixedFees floridaTreatment
          cappedClient = renderQuoteInvoiceMarkdown (inputFor "Acme" (RemunerationCapped (usd 150000)) capped False)
          feeQuote = quoteWith USD (RemunerationFee (usd 25000)) [] NoSurplusLinesTax
          feeClient = renderQuoteInvoiceMarkdown (inputFor "Acme" (RemunerationFee (usd 25000)) feeQuote False)
      cappedClient `shouldSatisfy` contains "Remuneration basis: Capped brokerage\n"
      cappedClient `shouldSatisfy` (not . contains "$150,000.00")
      feeClient `shouldSatisfy` contains "Remuneration basis: Fee\n"

  describe "the internal broker statement in Markdown" $ do
    let text = renderQuoteInvoiceMarkdown internalInput

    it "is the client invoice plus the remittance, under its own title" $ do
      text `shouldSatisfy` contains "# Internal broker statement"
      text `shouldSatisfy` contains "**INTERNAL - NOT FOR THE CLIENT**"
      text `shouldSatisfy` contains "**Gross total payable by insured: $1,585,400.00**"

    it "shows where the money goes, adding up to the gross total payable" $ do
      -- 1,302,000 + 3,000 + 75,400 + 5,000 + 200,000 = 1,585,400
      text `shouldSatisfy` contains "| Markets (net payable) | $1,302,000.00 |"
      text `shouldSatisfy` contains "| MGA (fees) | $3,000.00 |"
      text `shouldSatisfy` contains "| State of filing (FL) | $75,400.00 |"
      text `shouldSatisfy` contains "| Broker (fees retained) | $5,000.00 |"
      text `shouldSatisfy` contains "| Broker earnings | $200,000.00 |"
      text `shouldSatisfy` contains "| **Gross total payable by insured** | **$1,585,400.00** |"

    it "shows the per-carrier table" $ do
      text `shouldSatisfy` contains "| Market | Gross share | Brokerage retained | Attributed fees | Net payable |"
      text `shouldSatisfy` contains "| Lead Syndicate | $600,000.00 | $60,000.00 | $0.00 | $540,000.00 |"
      text `shouldSatisfy` contains "| Follow Co | $400,000.00 | $40,000.00 | $2,000.00 | $362,000.00 |"
      text `shouldSatisfy` contains "| Solo Insurer | $500,000.00 | $100,000.00 | $0.00 | $400,000.00 |"
      text `shouldSatisfy` contains "| **Total to markets** | **$1,500,000.00** | **$200,000.00** | **$2,000.00** | **$1,302,000.00** |"

    it "shows carrier fees that name no market on their own line" $ do
      let pooled = unwrap (mkQuoteFee "Admin fee" (usd 1000) False PayeeCarrier)
          quote' = quoteWith USD RemunerationBrokerage [pooled] NoSurplusLinesTax
          pooledText = renderQuoteInvoiceMarkdown (inputFor "Acme" RemunerationBrokerage quote' True)
      pooledText `shouldSatisfy` contains "| Carrier fees not attributed to a market |  |  | $1,000.00 | $1,000.00 |"
      pooledText `shouldSatisfy` contains "| **Total to markets** | **$1,500,000.00** | **$200,000.00** | **$1,000.00** | **$1,301,000.00** |"

    it "shows the brokerage actually kept back when brokerage is capped" $ do
      -- Brokerage of 200,000 against a cap of 150,000 is shared 60:40:100.
      let capped = quoteWith USD (RemunerationCapped (usd 150000)) mixedFees floridaTreatment
          cappedText = renderQuoteInvoiceMarkdown (inputFor "Acme" (RemunerationCapped (usd 150000)) capped True)
      cappedText `shouldSatisfy` contains "| Lead Syndicate | $600,000.00 | $45,000.00 | $0.00 | $555,000.00 |"
      cappedText `shouldSatisfy` contains "| Follow Co | $400,000.00 | $30,000.00 | $2,000.00 | $372,000.00 |"
      cappedText `shouldSatisfy` contains "| Solo Insurer | $500,000.00 | $75,000.00 | $0.00 | $425,000.00 |"
      cappedText `shouldSatisfy` contains "| **Total to markets** | **$1,500,000.00** | **$150,000.00** | **$2,000.00** | **$1,352,000.00** |"
      cappedText `shouldSatisfy` contains "| Broker earnings | $150,000.00 |"

    it "shows the cap and the fee in the remuneration basis" $ do
      let capped = quoteWith USD (RemunerationCapped (usd 150000)) mixedFees floridaTreatment
          cappedText = renderQuoteInvoiceMarkdown (inputFor "Acme" (RemunerationCapped (usd 150000)) capped True)
          feeQuote = quoteWith USD (RemunerationFee (usd 25000)) [] NoSurplusLinesTax
          feeText = renderQuoteInvoiceMarkdown (inputFor "Acme" (RemunerationFee (usd 25000)) feeQuote True)
      cappedText `shouldSatisfy` contains "Remuneration basis: Capped brokerage (cap $150,000.00)"
      feeText `shouldSatisfy` contains "Remuneration basis: Fee ($25,000.00)"

  describe "every figure matches the quote summary to the cent" $ do
    let currency = quoteCurrency brokerageQuote
        statementLines = maybe [] taxStatementLines (quoteTaxStatement brokerageQuote)
        figures =
          [ quoteGrossPlacedPremium brokerageQuote
          , quoteTotalFees brokerageQuote
          , quoteTotalTaxes brokerageQuote
          , quoteGrossTotalPayable brokerageQuote
          , quoteNetPayableToMarkets brokerageQuote
          , quoteNetPayableToMga brokerageQuote
          , quoteBrokerEarnings brokerageQuote
          , quoteFeesToBroker brokerageQuote
          ]
            ++ map snd (quoteMrcPremiums brokerageQuote)
            ++ map quoteFeeAmount (quoteFees brokerageQuote)
            ++ map taxLineAmount statementLines
            ++ map taxLineBase statementLines
            ++ concat [[carrierNetGrossPremium net, carrierNetBrokerageKept net, carrierNetAttributedFees net, carrierNetPayable net] | net <- quoteCarrierNets brokerageQuote]

    it "shows each figure in the Markdown statement" $ do
      let text = renderQuoteInvoiceMarkdown internalInput
      [formatMoney currency figure | figure <- figures, not (contains (formatMoney currency figure) text)] `shouldBe` []

    it "shows each figure in the HTML statement" $ do
      let html = renderQuoteInvoiceHtml internalInput
      [formatMoney currency figure | figure <- figures, not (contains (formatMoney currency figure) html)] `shouldBe` []

    it "shows each tax rate" $ do
      let text = renderQuoteInvoiceMarkdown clientInput
      map (\item -> renderPercent (taxLineRate item)) statementLines `shouldBe` ["4.94%", "0.06%"]
      text `shouldSatisfy` contains "4.94%"
      text `shouldSatisfy` contains "0.06%"

    it "adds up as the quote does: premium + fees + taxes = gross total payable" $ do
      sumMoney [quoteGrossPlacedPremium brokerageQuote, quoteTotalFees brokerageQuote, quoteTotalTaxes brokerageQuote]
        `shouldBe` quoteGrossTotalPayable brokerageQuote
      quoteReconciles brokerageQuote `shouldBe` True

  describe "the HTML page" $ do
    let html = renderQuoteInvoiceHtml clientInput

    it "is a complete page with print styles and no scripts or external files" $ do
      html `shouldSatisfy` contains "<!DOCTYPE html>"
      html `shouldSatisfy` contains "<meta charset=\"utf-8\">"
      html `shouldSatisfy` contains "@media print"
      html `shouldSatisfy` contains "</html>"
      html `shouldSatisfy` (not . contains "<script")
      html `shouldSatisfy` (not . contains "<link")
      html `shouldSatisfy` (not . contains "http://")
      html `shouldSatisfy` (not . contains "https://")

    it "shows the amount payable and the tables" $ do
      html `shouldSatisfy` contains "<p class=\"highlight\">Gross total payable by insured: $1,585,400.00</p>"
      html `shouldSatisfy` contains "<td>Florida surplus lines tax</td><td>Premium plus taxable fees</td><td class=\"num\">$1,508,000.00</td><td class=\"num\">4.94%</td><td class=\"num\">$74,495.20</td>"
      html `shouldSatisfy` contains "<tr class=\"total\">"

    it "does not show the internal part on the client's copy" $ do
      html `shouldSatisfy` (not . contains "Broker earnings")
      html `shouldSatisfy` (not . contains "INTERNAL")

    it "shows the internal part, clearly marked, when asked" $ do
      let internalHtml = renderQuoteInvoiceHtml internalInput
      internalHtml `shouldSatisfy` contains "<p class=\"internal\">INTERNAL - NOT FOR THE CLIENT</p>"
      internalHtml `shouldSatisfy` contains "<td>Broker earnings</td><td class=\"num\">$200,000.00</td>"
      internalHtml `shouldSatisfy` contains "<td>Follow Co</td><td class=\"num\">$400,000.00</td><td class=\"num\">$40,000.00</td><td class=\"num\">$2,000.00</td><td class=\"num\">$362,000.00</td>"

    it "escapes the insured's name and every other piece of text" $ do
      let hostile = "Acme <script>alert(1)</script> & \"Sons\""
          hostileFee = unwrap (mkQuoteFee "<img src=x onerror=alert(2)>" (usd 100) True PayeeBroker)
          hostileQuote = quoteWith USD RemunerationBrokerage [hostileFee] floridaTreatment
          page = renderQuoteInvoiceHtml (inputFor hostile RemunerationBrokerage hostileQuote True)
      page `shouldSatisfy` (not . contains "<script>")
      page `shouldSatisfy` (not . contains "<img")
      page `shouldSatisfy` contains "Acme &lt;script&gt;alert(1)&lt;/script&gt; &amp; &quot;Sons&quot;"
      page `shouldSatisfy` contains "&lt;img src=x onerror=alert(2)&gt;"
      page `shouldSatisfy` contains "<title>Internal broker statement - Acme &lt;script&gt;"

  describe "Markdown with awkward text" $ do
    it "keeps a pipe in a fee name from breaking the table" $ do
      let oddFee = unwrap (mkQuoteFee "Survey | Inspection" (usd 100) False PayeeBroker)
          quote' = quoteWith USD RemunerationBrokerage [oddFee] NoSurplusLinesTax
          text = renderQuoteInvoiceMarkdown (inputFor "Acme" RemunerationBrokerage quote' False)
      text `shouldSatisfy` contains "| Survey \\| Inspection | Broker | No | $100.00 |"

  describe "other quotes" $ do
    it "uses the quote's currency symbol throughout" $ do
      let gbp = quoteWith GBP RemunerationBrokerage [] NoSurplusLinesTax
          text = renderQuoteInvoiceMarkdown (inputFor "Acme" RemunerationBrokerage gbp False)
      text `shouldSatisfy` contains "£1,500,000.00"
      text `shouldSatisfy` (not . contains "$")
      text `shouldSatisfy` contains "- Currency: GBP"

    it "says so when no surplus lines tax applies" $ do
      let admitted = quoteWith USD RemunerationBrokerage [] NoSurplusLinesTax
          text = renderQuoteInvoiceMarkdown (inputFor "Acme" RemunerationBrokerage admitted False)
      text `shouldSatisfy` contains "- State of filing (NRRA home state): None (admitted placement, no surplus lines tax)"
      text `shouldSatisfy` contains "No surplus lines tax or stamping fee applies to this placement."
      text `shouldSatisfy` contains "No fees are charged."
      text `shouldSatisfy` contains "**Gross total payable by insured: $1,500,000.00**"

    it "shows the broker fee on a Fee account, in the tax base by default" $ do
      let feeQuote = quoteWith USD (RemunerationFee (usd 25000)) [] floridaTreatment
          text = renderQuoteInvoiceMarkdown (inputFor "Acme" (RemunerationFee (usd 25000)) feeQuote False)
      text `shouldSatisfy` contains "| Broker fee (in place of brokerage) | Broker | Yes | $25,000.00 |"
      text `shouldSatisfy` contains "| **Total fees** |  |  | **$25,000.00** |"
      text `shouldSatisfy` contains ("**Gross total payable by insured: " <> formatMoney USD (quoteGrossTotalPayable feeQuote) <> "**")
      quoteGrossTotalPayable feeQuote `shouldBe` Money 1601250

    it "shows the broker fee as outside the tax base when the quote says so" $ do
      let feeInput = (mkQuoteInput (standardMrcs USD) [] (RemunerationFee (usd 25000)) floridaTreatment) {quoteInputBrokerFeeTaxable = False}
          feeQuote = unwrap (buildQuote feeInput)
          text = renderQuoteInvoiceMarkdown (inputFor "Acme" (RemunerationFee (usd 25000)) feeQuote False)
      text `shouldSatisfy` contains "| Broker fee (in place of brokerage) | Broker | No | $25,000.00 |"

    it "shows a return premium with minus signs" $ do
      formatMoney USD (quoteGrossTotalPayable brokerageQuote `subtractMoney` Money 2000000) `shouldBe` "-$414,600.00"

  describe "the renewal comparison" $ do
    it "is left out unless renewal figures are supplied" $ do
      renderQuoteInvoiceMarkdown clientInput `shouldSatisfy` (not . contains "Renewal comparison")

    it "shows the expiring, flat-rate and change figures" $ do
      -- Expiring 1,000,000 on 100,000,000; renewal 1,062,500 on 125,000,000.
      let withRenewal = clientWithRenewal (Just (comparisonOf 1062500 (Just (usd 1062500))))
          text = renderQuoteInvoiceMarkdown withRenewal
      text `shouldSatisfy` contains "## Renewal comparison"
      text `shouldSatisfy` contains "- Expiring premium: $1,000,000.00"
      text `shouldSatisfy` contains "- Renewal premium (quoted): $1,062,500.00"
      text `shouldSatisfy` contains "- Expiring rate per 100 of TIV: 1.0000"
      text `shouldSatisfy` contains "- Renewal rate per 100 of TIV: 0.8500"
      text `shouldSatisfy` contains "- Exposure-adjusted flat-rate premium: $1,250,000.00"
      text `shouldSatisfy` contains "- Change from TIV: +$250,000.00"
      text `shouldSatisfy` contains "- Change from rate: -$187,500.00"
      text `shouldSatisfy` contains "- Pure rate change: -15%"
      text `shouldSatisfy` contains "- Gross year-on-year premium change: +6.25%"

    it "says when the quote is on target" $ do
      let withRenewal = clientWithRenewal (Just (comparisonOf 1062500 (Just (usd 1062500))))
          text = renderQuoteInvoiceMarkdown withRenewal
      text `shouldSatisfy` contains "- Target premium: $1,062,500.00"
      text `shouldSatisfy` contains "- Quoted against target: On target"

    it "shows the variance when the quote is above or below target" $ do
      let above = clientWithRenewal (Just (comparisonOf 1125000 (Just (usd 1062500))))
          below = clientWithRenewal (Just (comparisonOf 1000000 (Just (usd 1062500))))
      renderQuoteInvoiceMarkdown above `shouldSatisfy` contains "- Quoted against target: +$62,500.00 (quoted above target)"
      renderQuoteInvoiceMarkdown below `shouldSatisfy` contains "- Quoted against target: -$62,500.00 (quoted below target)"

    it "leaves out the target lines when there is no target" $ do
      let noTarget = clientWithRenewal (Just (comparisonOf 1062500 Nothing))
          text = renderQuoteInvoiceMarkdown noTarget
      text `shouldSatisfy` (not . contains "Target premium")
      text `shouldSatisfy` (not . contains "Quoted against target")

    it "works out the variance as quoted less target" $ do
      targetVariance (comparisonOf 1125000 (Just (usd 1062500))) `shouldBe` Just (usd 62500)
      targetVariance (comparisonOf 1125000 Nothing) `shouldBe` Nothing

    it "appears in the HTML too" $ do
      let withRenewal = clientWithRenewal (Just (comparisonOf 1062500 (Just (usd 1062500))))
          html = renderQuoteInvoiceHtml withRenewal
      html `shouldSatisfy` contains "<h2>Renewal comparison</h2>"
      html `shouldSatisfy` contains "<th>Pure rate change</th><td>-15%</td>"

  describe "the placement header" $ do
    let header = headerFor "Acme" RemunerationBrokerage

    it "keeps what it was given" $ do
      headerClientId header `shouldBe` ClientId "SC-000036"
      headerPlacementId header `shouldBe` PlacementId "SC-000036-P01"
      headerInsuredName header `shouldBe` "Acme"
      headerPolicyInception header `shouldBe` fromGregorian 2026 1 1
      headerPolicyExpiry header `shouldBe` fromGregorian 2026 12 31
      headerRemuneration header `shouldBe` RemunerationBrokerage

    it "strips spaces from the names" $ do
      let padded = unwrap (mkPlacementHeader (ClientId " C1 ") (PlacementId " P1 ") "  Acme  " (fromGregorian 2026 1 1) (fromGregorian 2026 12 31) RemunerationBrokerage)
      headerInsuredName padded `shouldBe` "Acme"
      headerClientId padded `shouldBe` ClientId "C1"

    it "refuses a missing client ID, placement ID or insured name" $ do
      let day = fromGregorian 2026 1 1
      mkPlacementHeader (ClientId " ") (PlacementId "P") "Acme" day day RemunerationBrokerage `shouldBe` Left InvoiceClientIdMissing
      mkPlacementHeader (ClientId "C") (PlacementId "") "Acme" day day RemunerationBrokerage `shouldBe` Left InvoicePlacementIdMissing
      mkPlacementHeader (ClientId "C") (PlacementId "P") "  " day day RemunerationBrokerage `shouldBe` Left InvoiceInsuredNameMissing

    it "refuses a policy period that ends before it starts, and accepts a one-day period" $ do
      let start = fromGregorian 2026 6 1
          end = fromGregorian 2026 5 31
      mkPlacementHeader (ClientId "C") (PlacementId "P") "Acme" start end RemunerationBrokerage
        `shouldBe` Left (InvoicePolicyPeriodBackwards start end)
      mkPlacementHeader (ClientId "C") (PlacementId "P") "Acme" start start RemunerationBrokerage `shouldSatisfy` isRight'

  describe "the inception-date guard" $ do
    let florida = unwrap (mkStateCode "FL")
        pricedOn day = quoteWith USD RemunerationBrokerage mixedFees (SurplusLinesTaxed defaultTaxTable (PlacementTaxState florida Nothing) day)
        header = headerFor "Wrenfield Solar Holdings LLC" RemunerationBrokerage
        inceptionDay = fromGregorian 2026 1 1
        guarded hdr summary internal = fmap (const ()) (mkInvoiceInput hdr summary Nothing internal)

    it "accepts a quote priced on the inception date" $ do
      guarded header (pricedOn inceptionDay) False `shouldSatisfy` isRight'

    it "refuses a quote priced on a different date, naming both dates" $ do
      let earlier = fromGregorian 2025 12 31
      guarded header (pricedOn earlier) False `shouldBe` Left (InvoiceTaxDateMismatch inceptionDay earlier)

    it "refuses a quote priced one day after inception too" $ do
      let later = fromGregorian 2026 1 2
      guarded header (pricedOn later) True `shouldBe` Left (InvoiceTaxDateMismatch inceptionDay later)

    it "applies the same rule to the internal statement and the client copy" $ do
      let earlier = fromGregorian 2025 6 1
      guarded header (pricedOn earlier) True `shouldSatisfy` isLeft'
      guarded header (pricedOn earlier) False `shouldSatisfy` isLeft'

    it "has nothing to compare for an admitted quote" $ do
      let admitted = quoteWith USD RemunerationBrokerage mixedFees NoSurplusLinesTax
      guarded header admitted False `shouldSatisfy` isRight'

isRight' :: Either a b -> Bool
isRight' result =
  case result of
    Right _ -> True
    Left _ -> False

isLeft' :: Either a b -> Bool
isLeft' = not . isRight'
