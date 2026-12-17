{-# LANGUAGE OverloadedStrings #-}

-- | Client invoices and quote sheets, as print-ready HTML or Markdown.
--
-- Insurance view: once a placement is priced, the client is sent one
-- number to pay and the breakdown behind it, and the broker keeps an
-- internal statement of where the money goes. Both come from the same
-- reconciled 'QuoteSummary', so the documents cannot disagree with the
-- engine. Nothing is recalculated here: this module only /lays out/ figures
-- the engine already worked out, to the cent.
--
-- A __client invoice__ shows the placement header, premium by MRC, fees,
-- surplus lines taxes and stamping fees (with rate and taxable base on every
-- line), the gross total payable by the insured and, if supplied, the
-- renewal comparison. An __internal broker statement__ adds the remittance
-- schedule: broker earnings, net payable to markets, MGA fees and the
-- per-carrier table. Switch it on with 'invoiceInputIncludeInternalRemittance'.
-- It is off by default in practice: the client invoice never shows the
-- broker's earnings or the cap on capped brokerage.
--
-- Haskell view: 'buildInvoiceDocument' turns the input into a small neutral
-- 'InvoiceDocument' (sections of facts, tables and notes, with every figure
-- already formatted as text). Then 'renderQuoteInvoiceHtml' and
-- 'renderQuoteInvoiceMarkdown' only decide how to draw it. Both are pure
-- functions with no files, no clock and no PDF library: save the HTML from
-- any browser as a PDF. Money is formatted from 'Scientific', never from
-- floating point.
module Workbench.Render.Invoice
  ( -- * What goes in
    PlacementHeader
  , headerClientId
  , headerPlacementId
  , headerInsuredName
  , headerPolicyInception
  , headerPolicyExpiry
  , headerRemuneration
  , mkPlacementHeader
  , RenewalComparison (..)
  , targetVariance
  , InvoiceInput
  , invoiceInputHeader
  , invoiceInputQuote
  , invoiceInputRenewal
  , invoiceInputIncludeInternalRemittance
  , mkInvoiceInput
  , InvoiceError (..)
    -- * The documents
  , renderQuoteInvoiceHtml
  , renderQuoteInvoiceMarkdown
    -- * The neutral document
  , InvoiceDocument (..)
  , InvoiceSection (..)
  , InvoiceBlock (..)
  , InvoiceCell (..)
  , buildInvoiceDocument
    -- * Formatting
  , formatMoney
  , formatSignedMoney
  , formatSignedPercent
  , currencySymbol
  , escapeHtml
  , escapeMarkdown
  ) where

import Data.Scientific (FPFormat (Fixed), formatScientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Money
import Workbench.Pricing
import Workbench.Pricing.Renewal
import Workbench.QuoteTotal
import Workbench.Tax

-- ---------------------------------------------------------------------------
-- What goes in

-- | The details a quote does not carry itself. Built only with
-- 'mkPlacementHeader'.
data PlacementHeader = PlacementHeader
  { headerStoredClientId :: ClientId
  , headerStoredPlacementId :: PlacementId
  , headerStoredInsuredName :: Text
  , headerStoredPolicyInception :: Day
  , headerStoredPolicyExpiry :: Day
  , headerStoredRemuneration :: Remuneration
  }
  deriving (Eq, Show)

headerClientId :: PlacementHeader -> ClientId
headerClientId = headerStoredClientId

headerPlacementId :: PlacementHeader -> PlacementId
headerPlacementId = headerStoredPlacementId

headerInsuredName :: PlacementHeader -> Text
headerInsuredName = headerStoredInsuredName

headerPolicyInception :: PlacementHeader -> Day
headerPolicyInception = headerStoredPolicyInception

headerPolicyExpiry :: PlacementHeader -> Day
headerPolicyExpiry = headerStoredPolicyExpiry

-- | How the broker is paid on the account, as given to the quote.
headerRemuneration :: PlacementHeader -> Remuneration
headerRemuneration = headerStoredRemuneration

-- | Why a header could not be built.
data InvoiceError
  = InvoiceClientIdMissing
  | InvoicePlacementIdMissing
  | InvoiceInsuredNameMissing
  | InvoicePolicyPeriodBackwards Day Day
  -- ^ Inception, then expiry, which is earlier.
  | InvoiceTaxDateMismatch Day Day
  -- ^ The header's inception date, then the date the tax schedule was
  -- chosen for, which is different.
  deriving (Eq, Show)

-- | Build the placement header. It needs a client ID, a placement ID, the
-- insured's name, and a policy period that does not end before it starts.
mkPlacementHeader ::
  ClientId -> PlacementId -> Text -> Day -> Day -> Remuneration -> Either InvoiceError PlacementHeader
mkPlacementHeader clientId placementId insured inception expiry remuneration
  | T.null (T.strip (clientIdText clientId)) = Left InvoiceClientIdMissing
  | T.null (T.strip (placementIdText placementId)) = Left InvoicePlacementIdMissing
  | T.null (T.strip insured) = Left InvoiceInsuredNameMissing
  | expiry < inception = Left (InvoicePolicyPeriodBackwards inception expiry)
  | otherwise =
      Right
        ( PlacementHeader
            (ClientId (T.strip (clientIdText clientId)))
            (PlacementId (T.strip (placementIdText placementId)))
            (T.strip insured)
            inception
            expiry
            remuneration
        )

-- | The renewal figures to show beside the quote.
data RenewalComparison = RenewalComparison
  { renewalComparisonAnalysis :: RenewalAnalysis
  , renewalComparisonTargetPremium :: Maybe Money
  -- ^ The broker's target premium, if one was set (see 'targetRenewalPremium').
  }
  deriving (Eq, Show)

-- | Quoted premium less target premium: above nil means the quote is over
-- target. 'Nothing' when no target was set.
targetVariance :: RenewalComparison -> Maybe Money
targetVariance comparison =
  case renewalComparisonTargetPremium comparison of
    Nothing -> Nothing
    Just target -> Just (subtractMoney (analysisRenewalPremium (renewalComparisonAnalysis comparison)) target)

-- | Everything a document is built from. Built only with 'mkInvoiceInput'.
data InvoiceInput = InvoiceInput
  { invoiceInputHeader :: PlacementHeader
  , invoiceInputQuote :: QuoteSummary
  , invoiceInputRenewal :: Maybe RenewalComparison
  , invoiceInputIncludeInternalRemittance :: Bool
  -- ^ 'False' for the client's copy; 'True' for the broker's internal statement.
  }

-- | Put an invoice input together. For a surplus lines quote, the date its
-- tax schedule was chosen for must be the policy inception date on the
-- header; otherwise the document would show rates for one date under a
-- policy period that starts on another. An admitted quote has no tax date
-- and passes.
mkInvoiceInput :: PlacementHeader -> QuoteSummary -> Maybe RenewalComparison -> Bool -> Either InvoiceError InvoiceInput
mkInvoiceInput header summary renewal internal =
  case quoteTaxStatement summary of
    Just statement
      | taxStatementApplicableDate statement /= headerPolicyInception header ->
          Left (InvoiceTaxDateMismatch (headerPolicyInception header) (taxStatementApplicableDate statement))
    _ -> Right (InvoiceInput header summary renewal internal)

-- ---------------------------------------------------------------------------
-- The neutral document

-- | A whole document: a title, and sections in order.
data InvoiceDocument = InvoiceDocument
  { invoiceDocumentTitle :: Text
  , invoiceDocumentInternal :: Bool
  -- ^ True for the internal broker statement.
  , invoiceDocumentSections :: [InvoiceSection]
  }
  deriving (Eq, Show)

-- | A heading and what is under it.
data InvoiceSection = InvoiceSection
  { invoiceSectionTitle :: Text
  , invoiceSectionBlocks :: [InvoiceBlock]
  }
  deriving (Eq, Show)

-- | One piece of a section.
data InvoiceBlock
  = BlockFacts [(Text, Text)]
  -- ^ Label and value pairs.
  | BlockTable [InvoiceCell] [[InvoiceCell]] (Maybe [InvoiceCell])
  -- ^ Column headings, rows, and an optional totals row.
  | BlockNote Text
  | BlockHighlight Text Text
  -- ^ A line that must stand out: the amount the insured pays.
  deriving (Eq, Show)

-- | A table cell. Numbers are drawn right-aligned.
data InvoiceCell = InvoiceCell
  { invoiceCellText :: Text
  , invoiceCellIsNumber :: Bool
  }
  deriving (Eq, Show)

textCell :: Text -> InvoiceCell
textCell value = InvoiceCell value False

numberCell :: Text -> InvoiceCell
numberCell value = InvoiceCell value True

-- | Lay the quote out as sections. Every figure comes straight from the
-- 'QuoteSummary' (or the renewal analysis), formatted in the quote's
-- currency.
buildInvoiceDocument :: InvoiceInput -> InvoiceDocument
buildInvoiceDocument input =
  InvoiceDocument
    { invoiceDocumentTitle = title
    , invoiceDocumentInternal = internal
    , invoiceDocumentSections =
        [headerSection input, premiumSection summary currency, feesSection summary currency, taxesSection summary currency, payableSection summary currency]
          ++ [renewalSection currency comparison | Just comparison <- [invoiceInputRenewal input]]
          ++ [remittanceSection input | internal]
    }
  where
    summary :: QuoteSummary
    summary = invoiceInputQuote input

    currency :: Currency
    currency = quoteCurrency summary

    internal :: Bool
    internal = invoiceInputIncludeInternalRemittance input

    title :: Text
    title =
      if internal
        then "Internal broker statement"
        else "Quote and invoice"

headerSection :: InvoiceInput -> InvoiceSection
headerSection input =
  InvoiceSection
    "Placement"
    [ BlockFacts
        [ ("Client ID", clientIdText (headerClientId header))
        , ("Placement ID", placementIdText (headerPlacementId header))
        , ("Insured", headerInsuredName header)
        , ("State of filing (NRRA home state)", filingState)
        , ("Policy period", T.pack (show (headerPolicyInception header)) <> " to " <> T.pack (show (headerPolicyExpiry header)))
        , ("Currency", currencyCode currency)
        , ("Remuneration basis", remunerationLabel internal currency (headerRemuneration header))
        ]
    ]
  where
    header :: PlacementHeader
    header = invoiceInputHeader input

    currency :: Currency
    currency = quoteCurrency (invoiceInputQuote input)

    internal :: Bool
    internal = invoiceInputIncludeInternalRemittance input

    filingState :: Text
    filingState =
      case quoteTaxStatement (invoiceInputQuote input) of
        Nothing -> "None (admitted placement, no surplus lines tax)"
        Just statement -> stateCodeText (taxStatementState statement)

-- | How the broker is paid. The client's copy names the basis only; the
-- internal statement adds the cap or fee.
remunerationLabel :: Bool -> Currency -> Remuneration -> Text
remunerationLabel internal currency remuneration =
  case remuneration of
    RemunerationBrokerage -> "Brokerage"
    RemunerationCapped cap ->
      if internal then "Capped brokerage (cap " <> formatMoney currency cap <> ")" else "Capped brokerage"
    RemunerationFee fee ->
      if internal then "Fee (" <> formatMoney currency fee <> ")" else "Fee"

premiumSection :: QuoteSummary -> Currency -> InvoiceSection
premiumSection summary currency =
  InvoiceSection
    "Premium by MRC"
    [ if any hasLayerFigures figures then withLimits else premiumOnly
    ]
  where
    figures :: [MrcLayerFigures]
    figures = quoteMrcLayerFigures summary

    hasLayerFigures :: MrcLayerFigures -> Bool
    hasLayerFigures figure = mrcFiguresEffectiveLimit figure /= Nothing

    totalRow :: Int -> [InvoiceCell]
    totalRow blanks =
      [textCell "Gross placed premium"] ++ replicate blanks (textCell "") ++ [numberCell (formatMoney currency (quoteGrossPlacedPremium summary))]

    -- No MRC has a layer: the plain two-column table.
    premiumOnly :: InvoiceBlock
    premiumOnly =
      BlockTable
        [textCell "MRC", numberCell "Premium placed"]
        [[textCell (mrcIdText mrcId), numberCell (formatMoney currency premium)] | (mrcId, premium) <- quoteMrcPremiums summary]
        (Just (totalRow 0))

    -- At least one MRC has a layer: show the limit it participates in and
    -- the rate on line. An MRC with no layer shows a dash.
    withLimits :: InvoiceBlock
    withLimits =
      BlockTable
        [textCell "MRC", numberCell "Effective limit", numberCell "Rate on line", numberCell "Premium placed"]
        [ [ textCell (mrcIdText mrcId)
          , numberCell (maybe dash (formatMoney currency) (limitOf mrcId))
          , numberCell (maybe dash formatRateOnLine (rolOf mrcId))
          , numberCell (formatMoney currency premium)
          ]
        | (mrcId, premium) <- quoteMrcPremiums summary
        ]
        (Just (totalRow 2))

    dash :: Text
    dash = "-"

    limitOf :: MrcId -> Maybe Money
    limitOf mrcId = lookupFigure mrcId mrcFiguresEffectiveLimit

    rolOf :: MrcId -> Maybe Percent
    rolOf mrcId = lookupFigure mrcId mrcFiguresRateOnLine

    lookupFigure :: MrcId -> (MrcLayerFigures -> Maybe a) -> Maybe a
    lookupFigure mrcId pick =
      case [pick figure | figure <- figures, mrcFiguresMrc figure == mrcId] of
        (found : _) -> found
        [] -> Nothing

feesSection :: QuoteSummary -> Currency -> InvoiceSection
feesSection summary currency =
  InvoiceSection
    "Fees"
    [ if null rows
        then BlockNote "No fees are charged."
        else
          BlockTable
            [textCell "Fee", textCell "Payable to", textCell "In tax base", numberCell "Amount"]
            rows
            (Just [textCell "Total fees", textCell "", textCell "", numberCell (formatMoney currency totalFees)])
    ]
  where
    rows :: [[InvoiceCell]]
    rows = fmap feeRow (quoteFees summary) ++ brokerFeeRow

    feeRow :: QuoteFee -> [InvoiceCell]
    feeRow fee =
      [ textCell (quoteFeeName fee)
      , textCell (feePayeeLabel (quoteFeePayee fee))
      , textCell (yesNo (quoteFeeTaxable fee))
      , numberCell (formatMoney currency (quoteFeeAmount fee))
      ]

    -- The broker's fee on a Fee account is in the tax base when the taxable
    -- fees on the quote are more than the taxable fee lines add up to.
    brokerFeeRow :: [[InvoiceCell]]
    brokerFeeRow =
      if quoteRemunerationFee summary > zeroMoney
        then
          [ [ textCell "Broker fee (in place of brokerage)"
            , textCell "Broker"
            , textCell (yesNo brokerFeeTaxable)
            , numberCell (formatMoney currency (quoteRemunerationFee summary))
            ]
          ]
        else []

    brokerFeeTaxable :: Bool
    brokerFeeTaxable =
      quoteTaxableFees summary > sumMoney [quoteFeeAmount fee | fee <- quoteFees summary, quoteFeeTaxable fee]

    totalFees :: Money
    totalFees = addMoney (quoteTotalFees summary) (quoteRemunerationFee summary)

yesNo :: Bool -> Text
yesNo flag = if flag then "Yes" else "No"

taxesSection :: QuoteSummary -> Currency -> InvoiceSection
taxesSection summary currency =
  InvoiceSection
    "Surplus lines taxes and stamping fees"
    ( [ case quoteTaxStatement summary of
        Nothing -> BlockNote "No surplus lines tax or stamping fee applies to this placement."
        Just statement ->
          BlockTable
            [textCell "Item", textCell "Worked on", numberCell "Taxable base", numberCell "Rate", numberCell "Amount"]
            [taxRow item | item <- taxStatementLines statement]
            (Just [textCell "Total taxes and stamping fees", textCell "", textCell "", textCell "", numberCell (formatMoney currency (quoteTotalTaxes summary))])
      ]
        ++ scheduleNote
    )
  where
    -- Which dated schedule the rates came from, so a reader can see that the
    -- inception date, not today's date, chose the rates.
    scheduleNote :: [InvoiceBlock]
    scheduleNote =
      case quoteTaxStatement summary of
        Nothing -> []
        Just statement ->
          [ BlockNote
              ( "Rates are from the "
                  <> stateCodeText (taxStatementState statement)
                  <> " schedule in force from "
                  <> T.pack (show (taxStatementScheduleEffectiveFrom statement))
                  <> ", applied as at "
                  <> T.pack (show (taxStatementApplicableDate statement))
                  <> "."
              )
          ]

    taxRow :: TaxLineItem -> [InvoiceCell]
    taxRow item =
      [ textCell (taxLineName item)
      , textCell (basisLabel (taxLineBasis item))
      , numberCell (formatMoney currency (taxLineBase item))
      , numberCell (renderPercent (taxLineRate item))
      , numberCell (formatMoney currency (taxLineAmount item))
      ]

basisLabel :: TaxableBasis -> Text
basisLabel basis =
  case basis of
    PremiumOnly -> "Premium"
    PremiumPlusFees -> "Premium plus taxable fees"

payableSection :: QuoteSummary -> Currency -> InvoiceSection
payableSection summary currency =
  InvoiceSection
    "Amount payable by the insured"
    [ BlockTable
        [textCell "Item", numberCell "Amount"]
        [ [textCell "Gross placed premium", numberCell (formatMoney currency (quoteGrossPlacedPremium summary))]
        , [textCell "Fees", numberCell (formatMoney currency (addMoney (quoteTotalFees summary) (quoteRemunerationFee summary)))]
        , [textCell "Surplus lines taxes and stamping fees", numberCell (formatMoney currency (quoteTotalTaxes summary))]
        ]
        Nothing
    , BlockHighlight "Gross total payable by insured" (formatMoney currency (quoteGrossTotalPayable summary))
    ]

renewalSection :: Currency -> RenewalComparison -> InvoiceSection
renewalSection currency comparison =
  InvoiceSection
    "Renewal comparison"
    [ BlockFacts
        ( [ ("Expiring premium", formatMoney currency (analysisExpiringPremium analysis))
          , ("Renewal premium (quoted)", formatMoney currency (analysisRenewalPremium analysis))
          , ("Expiring rate per 100 of TIV", formatRate (analysisExpiringRate analysis))
          , ("Renewal rate per 100 of TIV", formatRate (analysisRenewalRate analysis))
          , ("Exposure-adjusted flat-rate premium", formatMoney currency (analysisFlatRatePremium analysis))
          , ("Change from TIV", formatSignedMoney currency (analysisExposureDelta analysis))
          , ("Change from rate", formatSignedMoney currency (analysisRateDelta analysis))
          , ("Pure rate change", formatSignedPercent (analysisPureRateChange analysis))
          , ("Gross year-on-year premium change", formatSignedPercent (analysisGrossPremiumChange analysis))
          ]
            ++ targetFacts
        )
    ]
  where
    analysis :: RenewalAnalysis
    analysis = renewalComparisonAnalysis comparison

    targetFacts :: [(Text, Text)]
    targetFacts =
      case (renewalComparisonTargetPremium comparison, targetVariance comparison) of
        (Just target, Just variance) ->
          [ ("Target premium", formatMoney currency target)
          , ("Quoted against target", varianceText variance)
          ]
        _ -> []

    varianceText :: Money -> Text
    varianceText variance
      | variance > zeroMoney = formatSignedMoney currency variance <> " (quoted above target)"
      | variance < zeroMoney = formatSignedMoney currency variance <> " (quoted below target)"
      | otherwise = "On target"

-- | Premium per 100 of TIV, four decimal places.
formatRate :: Percent -> Text
formatRate (Percent points) = T.pack (formatScientific Fixed (Just 4) points)

remittanceSection :: InvoiceInput -> InvoiceSection
remittanceSection input =
  InvoiceSection
    "Internal: broker and market remittance"
    [ BlockNote "For the broker's records only. Do not send to the client."
    , BlockTable
        [textCell "Paid to", numberCell "Amount"]
        [ [textCell "Markets (net payable)", numberCell (money (quoteNetPayableToMarkets summary))]
        , [textCell "MGA (fees)", numberCell (money (quoteNetPayableToMga summary))]
        , [textCell taxPayee, numberCell (money (quoteTotalTaxes summary))]
        , [textCell "Broker (fees retained)", numberCell (money (quoteFeesToBroker summary))]
        , [textCell "Broker earnings", numberCell (money (quoteBrokerEarnings summary))]
        ]
        (Just [textCell "Gross total payable by insured", numberCell (money (quoteGrossTotalPayable summary))])
    , BlockNote "Per-carrier net payable"
    , BlockTable
        [textCell "Market", numberCell "Gross share", numberCell "Brokerage retained", numberCell "Attributed fees", numberCell "Net payable"]
        (fmap carrierRow nets ++ poolRow)
        ( Just
            [ textCell "Total to markets"
            , numberCell (money (sumMoney (map carrierNetGrossPremium nets)))
            , numberCell (money (sumMoney (map carrierNetBrokerageKept nets)))
            , numberCell (money (quoteFeesToCarriers summary))
            , numberCell (money (quoteNetPayableToMarkets summary))
            ]
        )
    ]
  where
    summary :: QuoteSummary
    summary = invoiceInputQuote input

    currency :: Currency
    currency = quoteCurrency summary

    money :: Money -> Text
    money = formatMoney currency

    nets :: [CarrierNet]
    nets = quoteCarrierNets summary

    taxPayee :: Text
    taxPayee =
      case quoteTaxStatement summary of
        Nothing -> "State (no surplus lines tax)"
        Just statement -> "State of filing (" <> stateCodeText (taxStatementState statement) <> ")"

    carrierRow :: CarrierNet -> [InvoiceCell]
    carrierRow net =
      [ textCell (carrierNetMarket net)
      , numberCell (money (carrierNetGrossPremium net))
      , numberCell (money (carrierNetBrokerageKept net))
      , numberCell (money (carrierNetAttributedFees net))
      , numberCell (money (carrierNetPayable net))
      ]

    poolRow :: [[InvoiceCell]]
    poolRow =
      if quoteUnattributedCarrierFees summary > zeroMoney
        then
          [ [ textCell "Carrier fees not attributed to a market"
            , textCell ""
            , textCell ""
            , numberCell (money (quoteUnattributedCarrierFees summary))
            , numberCell (money (quoteUnattributedCarrierFees summary))
            ]
          ]
        else []

-- ---------------------------------------------------------------------------
-- Formatting

-- | The symbol written before an amount.
currencySymbol :: Currency -> Text
currencySymbol currency =
  case currency of
    USD -> "$"
    GBP -> "£"
    EUR -> "€"
    CAD -> "CA$"
    AUD -> "A$"
    NZD -> "NZ$"
    SGD -> "S$"
    HKD -> "HK$"
    JPY -> "¥"
    CHF -> "CHF "

-- | An amount in the currency with thousand separators and two decimals,
-- for example @$1,500,000.00@. The amount is rounded to the cent first
-- (halves away from zero) and a negative amount shows a leading minus.
-- | A rate on line to exactly four places, as 2.0000%. A whole percentage
-- would read as 2%, which hides the precision the rate was worked to.
formatRateOnLine :: Percent -> Text
formatRateOnLine (Percent points) = T.pack (formatScientific Fixed (Just 4) points) <> "%"

formatMoney :: Currency -> Money -> Text
formatMoney currency amount =
  let Money rounded = roundToCents amount
      digits = T.pack (formatScientific Fixed (Just 2) (abs rounded))
      (whole, cents) = T.breakOn "." digits
      sign = if rounded < 0 then "-" else ""
   in sign <> currencySymbol currency <> groupThousands whole <> cents

-- | Like 'formatMoney' but a positive amount shows a leading plus, so a
-- change reads as a change.
formatSignedMoney :: Currency -> Money -> Text
formatSignedMoney currency amount =
  if roundToCents amount > zeroMoney
    then "+" <> formatMoney currency amount
    else formatMoney currency amount

-- | A percentage change with a leading plus when it is positive.
formatSignedPercent :: Percent -> Text
formatSignedPercent percent =
  if percentPoints percent > 0
    then "+" <> renderPercent percent
    else renderPercent percent

-- | Put a comma between each group of three digits: @1500000@ becomes @1,500,000@.
groupThousands :: Text -> Text
groupThousands digits = T.pack (reverse (insertCommas (reverse (T.unpack digits))))
  where
    insertCommas :: String -> String
    insertCommas characters =
      case splitAt 3 characters of
        (group', []) -> group'
        (group', rest) -> group' ++ "," ++ insertCommas rest

-- | Make text safe to put inside HTML: the five characters that can break
-- out of markup or an attribute are replaced.
escapeHtml :: Text -> Text
escapeHtml = T.concatMap escapeOne
  where
    escapeOne :: Char -> Text
    escapeOne character =
      case character of
        '&' -> "&amp;"
        '<' -> "&lt;"
        '>' -> "&gt;"
        '"' -> "&quot;"
        '\'' -> "&#39;"
        _ -> T.singleton character

-- | Make text safe to put in a Markdown table cell or line: characters that
-- Markdown or inline HTML would act on get a backslash or become entities,
-- and line breaks become spaces.
escapeMarkdown :: Text -> Text
escapeMarkdown = T.concatMap escapeOne
  where
    escapeOne :: Char -> Text
    escapeOne character =
      case character of
        '\\' -> "\\\\"
        '|' -> "\\|"
        '*' -> "\\*"
        '_' -> "\\_"
        '`' -> "\\`"
        '[' -> "\\["
        ']' -> "\\]"
        '<' -> "&lt;"
        '>' -> "&gt;"
        '&' -> "&amp;"
        '\n' -> " "
        '\r' -> " "
        _ -> T.singleton character

-- ---------------------------------------------------------------------------
-- HTML

-- | A complete, self-contained HTML page (no scripts, no external files)
-- with print-friendly styles. Open it in any browser and print or save it
-- as a PDF.
renderQuoteInvoiceHtml :: InvoiceInput -> Text
renderQuoteInvoiceHtml input =
  T.unlines
    ( [ "<!DOCTYPE html>"
      , "<html lang=\"en\">"
      , "<head>"
      , "<meta charset=\"utf-8\">"
      , "<title>" <> escapeHtml pageTitle <> "</title>"
      , "<style>"
      , stylesheet
      , "</style>"
      , "</head>"
      , "<body>"
      , "<h1>" <> escapeHtml (invoiceDocumentTitle document) <> "</h1>"
      ]
        ++ [ "<p class=\"internal\">INTERNAL - NOT FOR THE CLIENT</p>" | invoiceDocumentInternal document ]
        ++ concatMap sectionHtml (invoiceDocumentSections document)
        ++ ["</body>", "</html>"]
    )
  where
    document :: InvoiceDocument
    document = buildInvoiceDocument input

    pageTitle :: Text
    pageTitle = invoiceDocumentTitle document <> " - " <> headerInsuredName (invoiceInputHeader input)

stylesheet :: Text
stylesheet =
  T.intercalate
    "\n"
    [ "body { font-family: Helvetica, Arial, sans-serif; color: #1a1a1a; max-width: 900px; margin: 2em auto; padding: 0 1em; }"
    , "h1 { font-size: 1.6em; border-bottom: 2px solid #1a1a1a; padding-bottom: 0.2em; }"
    , "h2 { font-size: 1.15em; margin-top: 1.6em; }"
    , "table { border-collapse: collapse; width: 100%; margin: 0.5em 0; }"
    , "th, td { border-bottom: 1px solid #ccc; padding: 0.35em 0.6em; text-align: left; }"
    , "th { background: #f0f0f0; }"
    , "td.num, th.num { text-align: right; font-variant-numeric: tabular-nums; }"
    , "tr.total td { font-weight: bold; border-top: 2px solid #1a1a1a; }"
    , "table.facts th { width: 40%; background: none; font-weight: normal; color: #555; }"
    , "p.highlight { font-size: 1.25em; font-weight: bold; text-align: right; border-top: 2px solid #1a1a1a; padding-top: 0.4em; }"
    , "p.note { color: #555; font-style: italic; }"
    , "p.internal { background: #fff3cd; border: 1px solid #c9a227; padding: 0.4em 0.8em; font-weight: bold; }"
    , "@media print {"
    , "  body { margin: 0; max-width: none; }"
    , "  h2 { page-break-after: avoid; }"
    , "  table, tr { page-break-inside: avoid; }"
    , "  p.internal { border: 1px solid #000; background: none; }"
    , "}"
    ]

sectionHtml :: InvoiceSection -> [Text]
sectionHtml section =
  ("<h2>" <> escapeHtml (invoiceSectionTitle section) <> "</h2>")
    : concatMap blockHtml (invoiceSectionBlocks section)

blockHtml :: InvoiceBlock -> [Text]
blockHtml block =
  case block of
    BlockFacts facts ->
      ["<table class=\"facts\">"]
        ++ [ "<tr><th>" <> escapeHtml label <> "</th><td>" <> escapeHtml value <> "</td></tr>" | (label, value) <- facts ]
        ++ ["</table>"]
    BlockTable headings rows totals ->
      ["<table>"]
        ++ ["<tr>" <> T.concat (map (cellHtml "th") headings) <> "</tr>"]
        ++ [ "<tr>" <> T.concat (map (cellHtml "td") row) <> "</tr>" | row <- rows ]
        ++ [ "<tr class=\"total\">" <> T.concat (map (cellHtml "td") totalRow) <> "</tr>" | Just totalRow <- [totals] ]
        ++ ["</table>"]
    BlockNote note -> ["<p class=\"note\">" <> escapeHtml note <> "</p>"]
    BlockHighlight label value ->
      ["<p class=\"highlight\">" <> escapeHtml label <> ": " <> escapeHtml value <> "</p>"]

cellHtml :: Text -> InvoiceCell -> Text
cellHtml tag cell =
  let classAttribute = if invoiceCellIsNumber cell then " class=\"num\"" else ""
   in "<" <> tag <> classAttribute <> ">" <> escapeHtml (invoiceCellText cell) <> "</" <> tag <> ">"

-- ---------------------------------------------------------------------------
-- Markdown

-- | The same document as Markdown: headings, bullet facts and pipe tables.
-- Good for an email, a terminal and golden tests.
renderQuoteInvoiceMarkdown :: InvoiceInput -> Text
renderQuoteInvoiceMarkdown input =
  T.unlines
    ( ["# " <> escapeMarkdown (invoiceDocumentTitle document), ""]
        ++ [ "**INTERNAL - NOT FOR THE CLIENT**" | invoiceDocumentInternal document ]
        ++ [ "" | invoiceDocumentInternal document ]
        ++ concatMap sectionMarkdown (invoiceDocumentSections document)
    )
  where
    document :: InvoiceDocument
    document = buildInvoiceDocument input

sectionMarkdown :: InvoiceSection -> [Text]
sectionMarkdown section =
  ["## " <> escapeMarkdown (invoiceSectionTitle section), ""]
    ++ concatMap blockMarkdown (invoiceSectionBlocks section)

blockMarkdown :: InvoiceBlock -> [Text]
blockMarkdown block =
  case block of
    BlockFacts facts ->
      [ "- " <> escapeMarkdown label <> ": " <> escapeMarkdown value | (label, value) <- facts ] ++ [""]
    BlockTable headings rows totals ->
      [ rowMarkdown False headings
      , "|" <> T.concat [if invoiceCellIsNumber cell then " ---: |" else " --- |" | cell <- headings]
      ]
        ++ map (rowMarkdown False) rows
        ++ [ rowMarkdown True totalRow | Just totalRow <- [totals] ]
        ++ [""]
    BlockNote note -> ["_" <> escapeMarkdown note <> "_", ""]
    BlockHighlight label value -> ["**" <> escapeMarkdown label <> ": " <> escapeMarkdown value <> "**", ""]

-- | One table row. On a totals row each cell that has text is made bold;
-- the bold marks go on after escaping, so they are not escaped themselves.
rowMarkdown :: Bool -> [InvoiceCell] -> Text
rowMarkdown bold cells = "|" <> T.concat [" " <> cellText cell <> " |" | cell <- cells]
  where
    cellText :: InvoiceCell -> Text
    cellText cell =
      let escaped = escapeMarkdown (invoiceCellText cell)
       in if bold && not (T.null escaped) then "**" <> escaped <> "**" else escaped
