{-# LANGUAGE OverloadedStrings #-}

-- | The HTTP front door to the engine.
--
-- In insurance terms: this is the broker's counter. A screen (the React
-- front end) hands in a request - an SOV file, a set of market lines, a
-- quote, a loss - and gets back the engine's worked answer, or a plain
-- English reason why the engine will not do it. No business rule lives
-- here: every figure is worked out by the pure @Workbench.*@ modules, and
-- this module only reads the request and writes the reply.
--
-- Every endpoint is a pure function from the request body to either a list
-- of plain-English refusals or a reply, so it can be tested without a
-- network. 'apiApplication' wraps those functions in an HTTP server.
--
-- All refusals come back as HTTP 400 with @{"ok": false, "errors": [...]}@.
-- This server has no sign-in of its own; run it on a trusted network or
-- behind the access-code gate.
module Workbench.Api
  ( -- * The server
    ApiSettings (..)
  , defaultApiSettings
  , apiApplication
  , runApi
  , engineVersion
    -- * The endpoints as pure functions
  , Handler
  , healthReply
  , sovImportHandler
  , placementSignHandler
  , quoteCalculateHandler
  , quoteFromInForceHandler
  , claimsRecoverHandler
  ) where

import Data.Aeson
  ( Object
  , Value (..)
  , eitherDecode
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.=)
  )
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (JSONPathElement (Index, Key), Parser, parseEither, (<?>))
import Data.ByteString (ByteString)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Scientific (FPFormat (Fixed), Scientific, formatScientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Data.Foldable (toList)
import Data.String (fromString)
import Network.HTTP.Types (Status, status400, status404)
import Network.Wai (Application, Middleware)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setPort)
import Network.Wai.Middleware.Cors
  ( CorsResourcePolicy (..)
  , cors
  , simpleCorsResourcePolicy
  )
import Web.Scotty (ActionM, ScottyM, body, get, json, notFound, post, scottyApp, status)
import Workbench.ClaimRecovery
import Workbench.Currency (Currency, currencyCode)
import Workbench.Deductible
import Workbench.Identifiers (ClientId (..), LineId (..), MrcId (..), PlacementId (..))
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Peril
import Workbench.PostBind.InForce (LineInForce (..), LineStanding (..), MrcInForce (..))
import Workbench.Pricing
import Workbench.Pricing.Renewal
import Workbench.QuoteTotal
import Workbench.QuoteTotal.InForce (buildQuoteFromInForce)
import Workbench.Render.Invoice
import Workbench.Signing
import Workbench.Sov.Fields (ColumnMapping, fieldKey)
import Workbench.Sov.Import (SovImport (..), importSovText)
import Workbench.Sov.Tiv
import Workbench.Sov.Types
import Workbench.Tax
import Workbench.Validation (ValidationError (..), explain)

import Workbench.Api.Json

-- ---------------------------------------------------------------------------
-- The server

-- | Where the server listens and which web pages may call it.
data ApiSettings = ApiSettings
  { apiSettingsHost :: String
  -- ^ The network address to listen on. Loopback by default, so only this
  -- machine can reach the engine until you choose otherwise.
  , apiSettingsPort :: Int
  , apiSettingsCorsOrigins :: Maybe [ByteString]
  -- ^ The web origins allowed to call the engine from a browser, such as
  -- @http://localhost:5173@. 'Nothing' allows any origin.
  }

-- | Port 8080 on this machine only, any web origin.
defaultApiSettings :: ApiSettings
defaultApiSettings =
  ApiSettings
    { apiSettingsHost = "127.0.0.1"
    , apiSettingsPort = 8080
    , apiSettingsCorsOrigins = Nothing
    }

-- | The version the health check reports.
engineVersion :: Text
engineVersion = "0.1.0.0"

-- | Start the server and run until it is stopped.
runApi :: ApiSettings -> IO ()
runApi settings = do
  application <- apiApplication (apiSettingsCorsOrigins settings)
  let warpSettings =
        setPort (apiSettingsPort settings) (setHost (fromString (apiSettingsHost settings)) defaultSettings)
  runSettings warpSettings application

-- | The whole HTTP application, with browser access (CORS) switched on.
apiApplication :: Maybe [ByteString] -> IO Application
apiApplication origins = do
  application <- scottyApp routes
  pure (corsMiddleware origins application)

-- | Let the front end, running on another address, call the engine.
corsMiddleware :: Maybe [ByteString] -> Middleware
corsMiddleware origins =
  cors
    ( const
        ( Just
            simpleCorsResourcePolicy
              { corsOrigins = fmap (\listed -> (listed, False)) origins
              , corsMethods = ["GET", "POST", "OPTIONS"]
              , corsRequestHeaders = ["Content-Type"]
              }
        )
    )

-- | Every route the engine answers.
routes :: ScottyM ()
routes = do
  get "/health" (json healthReply)
  post "/api/sov/import" (respond sovImportHandler)
  post "/api/placement/sign" (respond placementSignHandler)
  post "/api/quote/calculate" (respond quoteCalculateHandler)
  post "/api/quote/from-inforce" (respond quoteFromInForceHandler)
  post "/api/claims/recover" (respond claimsRecoverHandler)
  notFound (refusalReply status404 ["There is no such endpoint."])

-- | An endpoint: the request body in, plain-English refusals or a reply out.
type Handler = Value -> Either [Text] Value

-- | Read the body as JSON, run the endpoint, and write the reply.
respond :: Handler -> ActionM ()
respond handler = do
  raw <- body
  case eitherDecode raw of
    Left problem ->
      refusalReply
        status400
        ["The request body is not valid JSON (" <> T.pack problem <> "). Send one JSON object."]
    Right request ->
      case handler request of
        Left problems -> refusalReply status400 problems
        Right reply -> json reply

-- | The refusal shape every endpoint uses.
refusalReply :: Status -> [Text] -> ActionM ()
refusalReply code problems = do
  status code
  json (object ["ok" .= False, "errors" .= problems])

-- | The reply to the health check.
healthReply :: Value
healthReply = okWith ["status" .= ("ok" :: Text), "engineVersion" .= engineVersion]

-- ---------------------------------------------------------------------------
-- Reading requests

-- | Run a reader over the request, turning a failure into a refusal.
readRequest :: (Value -> Parser request) -> Value -> Either [Text] request
readRequest reader request =
  case parseEither reader request of
    Left problem -> Left [tidyParseMessage problem]
    Right found -> Right found

-- | Turn an engine refusal into the endpoint's own refusal list.
engineRefusal :: (problem -> ValidationError) -> Either problem value -> Either [Text] value
engineRefusal wrap result =
  case result of
    Left problem -> Left [explain (wrap problem)]
    Right value -> Right value

-- | A list of things read one by one from an array field.
listAt :: Object -> Text -> (Value -> Parser item) -> Parser [item]
listAt obj name reader = do
  found <- obj .:? Key.fromText name
  case found of
    Nothing -> pure []
    Just (Array items) ->
      -- Name the position of the item in any refusal, e.g. "lines[1]".
      (traverse (\(position, item) -> reader item <?> Index position) (zip [0 ..] (toList items))) <?> Key (Key.fromText name)
    Just _ -> fail (T.unpack (name <> " must be a list."))

-- | A required array field.
requiredListAt :: Object -> Text -> (Value -> Parser item) -> Parser [item]
requiredListAt obj name reader = do
  items <- listAt obj name reader
  if null items && not (KeyMap.member (Key.fromText name) obj)
    then fail (T.unpack ("'" <> name <> "' is required."))
    else pure items

-- ---------------------------------------------------------------------------
-- POST /api/sov/import

-- | Read an SOV (as CSV text or as rows of JSON) and give back the locations,
-- the TIV breakdown and the warnings.
sovImportHandler :: Handler
sovImportHandler request = do
  csvText <- readRequest readSovBody request
  imported <- engineRefusal ImportProblem (importSovText csvText)
  let mapping = sovImportMapping imported
      locations = map (locationValue mapping) (sovImportRows imported)
      warnings =
        [ warningValue (sovRowSourceNumber row) warning
        | row <- sovImportRows imported
        , warning <- sovRowWarnings row
        ]
  Right
    ( okWith
        [ "headerRow" .= sovImportHeaderRow imported
        , "columns" .= sovImportColumns imported
        , "mapping" .= object [Key.fromText (fieldKey field) .= column | (field, column) <- Map.toList mapping]
        , "ignoredColumns" .= sovImportIgnoredColumns imported
        , "excludedRows" .= sovImportExcludedRows imported
        , "locations" .= locations
        , "summary" .= summaryValue (sovImportSummary imported)
        , "warnings" .= warnings
        ]
    )

-- | The SOV as text: either @{"csv": "..."}@ or @{"rows": [{...}, ...]}@.
readSovBody :: Value -> Parser Text
readSovBody =
  withObject "request" $ \obj -> do
    csv <- obj .:? "csv"
    rows <- obj .:? "rows"
    case (csv, rows) of
      (Just text, Nothing) -> pure text
      (Nothing, Just rowValues) -> rowsToCsv rowValues
      (Nothing, Nothing) -> fail "Send the SOV as 'csv' (text) or 'rows' (a list of objects)."
      (Just _, Just (_ :: [Value])) -> fail "Send either 'csv' or 'rows', not both."

-- | Lay JSON rows out as CSV text so they go through the same importer.
rowsToCsv :: [Value] -> Parser Text
rowsToCsv rowValues = do
  rowObjects <- traverse asObject rowValues
  let headers = nub (concatMap (map fst . KeyMap.toList) rowObjects)
  cellRows <- traverse (\rowObject -> traverse (cellText rowObject) headers) rowObjects
  pure (T.intercalate "\n" (map csvLine (map Key.toText headers : cellRows)))
  where
    asObject :: Value -> Parser Object
    asObject (Object found) = pure found
    asObject _ = fail "Each SOV row must be a JSON object."

    cellText :: Object -> Key.Key -> Parser Text
    cellText rowObject header =
      case KeyMap.lookup header rowObject of
        Nothing -> pure ""
        Just Null -> pure ""
        Just (String text) -> pure text
        Just (Number number) -> pure (T.pack (formatScientific Fixed Nothing number))
        Just (Bool flag) -> pure (if flag then "true" else "false")
        Just _ -> fail "SOV cells must be text, numbers, true/false or null."

    csvLine :: [Text] -> Text
    csvLine cells = T.intercalate "," (map quoteCell cells)

    quoteCell :: Text -> Text
    quoteCell cell = "\"" <> T.replace "\"" "\"\"" cell <> "\""

-- | One location: what the schedule said, and the values read from it.
locationValue :: ColumnMapping -> SovRow -> Value
locationValue mapping row =
  let values = calculateLocationValues mapping row
   in object
        [ "sourceRow" .= sovRowSourceNumber row
        , "values"
            .= object
              [ Key.fromText (fieldKey field) .= sovValueJson cell
              | (field, cell) <- Map.toList (sovRowValues row)
              ]
        , "building" .= bucketValue (locationBuilding values)
        , "bpp" .= bucketValue (locationBpp values)
        , "biEe" .= bucketValue (locationBiEe values)
        , "tiv" .= maybeMoneyValue (locationTiv values)
        , "tivSource" .= fmap tivSourceText (locationTivSource values)
        , "blankComponents" .= map fieldKey (locationBlankComponents values)
        , "unreadableComponents" .= map fieldKey (locationUnreadableComponents values)
        , "warnings" .= map (warningValue (sovRowSourceNumber row)) (sovRowWarnings row)
        ]

-- | A cell as the schedule held it.
sovValueJson :: SovValue -> Value
sovValueJson cell =
  case cell of
    SovMissing -> Null
    SovText text -> String text
    SovNumber number -> Number number

-- | One of Building, BPP or BI/EE at a location.
bucketValue :: BucketReading -> Value
bucketValue reading =
  case reading of
    BucketNotSupplied -> object ["status" .= ("notSupplied" :: Text), "amount" .= Null]
    BucketUnreadable -> object ["status" .= ("unreadable" :: Text), "amount" .= Null]
    BucketAmount amount -> object ["status" .= ("amount" :: Text), "amount" .= moneyValue amount]

-- | Where a location's TIV came from.
tivSourceText :: TivSource -> Text
tivSourceText source =
  case source of
    TivFromSource -> "tivColumn"
    TivFromComponents -> "sumOfComponents"

-- | One finding on a row.
warningValue :: Int -> SovWarning -> Value
warningValue rowNumber warning =
  object
    [ "row" .= rowNumber
    , "field" .= fmap fieldKey (sovWarningField warning)
    , "severity" .= severityText (sovWarningSeverity warning)
    , "message" .= sovWarningMessage warning
    ]

-- | The schedule totals.
summaryValue :: ValueSummary -> Value
summaryValue summary =
  object
    [ "locationCount" .= valueSummaryLocationCount summary
    , "tiv" .= moneyValue (valueSummaryTiv summary)
    , "locationsWithoutTiv" .= valueSummaryLocationsWithoutTiv summary
    , "building" .= maybeMoneyValue (valueSummaryBuilding summary)
    , "bpp" .= maybeMoneyValue (valueSummaryBpp summary)
    , "biEe" .= maybeMoneyValue (valueSummaryBiEe summary)
    , "unmappedComponents" .= map fieldKey (valueSummaryUnmappedComponents summary)
    , "reconciliation" .= reconciliationValue (valueSummaryReconciliation summary)
    ]

-- | Whether the components add up to the TIV the schedule stated.
reconciliationValue :: Reconciliation -> Value
reconciliationValue reconciliation =
  case reconciliation of
    ReconciliationNotPossible -> object ["status" .= ("notPossible" :: Text), "difference" .= Null]
    ReconciliationAgrees -> object ["status" .= ("agrees" :: Text), "difference" .= Null]
    ReconciliationDiffers difference -> object ["status" .= ("differs" :: Text), "difference" .= moneyValue difference]

-- ---------------------------------------------------------------------------
-- Lines

-- | Read one market's line. @signed@ is optional; when given, it is signed by
-- hand as of the given day.
readLine :: Day -> Value -> Parser Line
readLine asOf =
  withObject "line" $ \obj -> do
    market <- obj .: "market"
    roleWord <- obj .: "role"
    role <- parseRole roleWord
    written <- shareAt obj "written"
    firmnessWord <- obj .:? "firmness"
    validUntil <- obj .:? "validUntil"
    signed <- optShareAt obj "signed"
    started <- refuse LineProblem (mkLine market role written)
    withFirmness <- case firmnessWord of
      Nothing -> pure started
      Just word -> do
        firmness <- parseFirmness word
        refuse LineProblem (setFirmness firmness started)
    withDate <- case validUntil of
      Nothing -> pure withFirmness
      Just day -> refuse LineProblem (setValidUntil (Just day) withFirmness)
    case signed of
      Nothing -> pure withDate
      Just share -> refuse LineProblem (signByHand asOf share withDate)

-- | A line as the reply shows it.
lineValue :: Line -> Value
lineValue line =
  object
    [ "market" .= lineMarket line
    , "role" .= roleText (lineRole line)
    , "written" .= percentValue (lineWritten line)
    , "signed" .= percentValue (lineSigned line)
    , "signedByHand" .= lineSignedByHand line
    , "firmness" .= firmnessText (lineFirmness line)
    , "validUntil" .= lineValidUntil line
    , "status" .= statusText (lineStatus line)
    ]

-- ---------------------------------------------------------------------------
-- POST /api/placement/sign

-- | Sign a set of lines to an order, pro rata, and report the capacity.
placementSignHandler :: Handler
placementSignHandler request = do
  (asOf, orderPoints, marketLines) <- readRequest readSignRequest request
  order <- engineRefusal SigningProblem (mkOrder orderPoints)
  signedLines <- engineRefusal SigningProblem (signProRata asOf order marketLines)
  let check = checkSignedToOrder asOf order signedLines
  Right
    ( okWith
        [ "lines" .= map lineValue signedLines
        , "order" .= percentValue order
        , "capacitySecured" .= percentValue (capacitySecured asOf signedLines)
        , "indicationTotal" .= percentValue (indicationTotal asOf signedLines)
        , "writtenTotal" .= percentValue (writtenTotal signedLines)
        , "signedTotal" .= percentValue (signedTotal signedLines)
        , "orderCheck" .= orderCheckValue check
        ]
    )

-- | The day, the order, and the lines to sign.
readSignRequest :: Value -> Parser (Day, Scientific, [Line])
readSignRequest =
  withObject "request" $ \obj -> do
    asOf <- obj .: "asOf"
    order <- obj .: "order"
    marketLines <- requiredListAt obj "lines" (readLine asOf)
    pure (asOf, order, marketLines)

-- | Whether the placement is signed to its order.
orderCheckValue :: OrderCheck -> Value
orderCheckValue check =
  case check of
    SignedToOrder -> object ["status" .= ("signedToOrder" :: Text)]
    NotSignedToOrder total -> object ["status" .= ("notSignedToOrder" :: Text), "signedTotal" .= percentValue total]
    OrderAboveCapacity capacity indications ->
      object
        [ "status" .= ("orderAboveCapacity" :: Text)
        , "capacitySecured" .= percentValue capacity
        , "indicationTotal" .= percentValue indications
        ]

-- ---------------------------------------------------------------------------
-- Layers

-- | Read a layer: type, limit, attachment and (optionally) its slice share.
readLayer :: Value -> Parser Layer
readLayer =
  withObject "layer" $ \obj -> do
    typeWord <- obj .: "type"
    kind <- parseLayerTypeWord typeWord
    limit <- moneyAt obj "limit"
    attachment <- moneyAtOr obj "attachment"
    share <- optShareAt obj "sliceShare"
    started <- refuse LayerProblem (mkLayer kind limit attachment)
    case share of
      Nothing -> pure started
      Just sliceShare -> refuse LayerProblem (setLayerSliceShare sliceShare started)

-- | A layer as the reply shows it.
layerValue :: Layer -> Value
layerValue layer =
  object
    [ "type" .= layerTypeLabel (layerType layer)
    , "limit" .= moneyValue (layerLimit layer)
    , "attachment" .= moneyValue (layerAttachment layer)
    , "top" .= moneyValue (layerTop layer)
    , "sliceShare" .= percentValue (layerSliceShare layer)
    , "effectiveLimit" .= moneyValue (effectiveLayerLimit layer)
    ]

-- ---------------------------------------------------------------------------
-- The quote request, shared by the two quote endpoints

-- | The parts of a quote request that do not depend on where the MRCs come from.
data QuoteCommon = QuoteCommon
  { quoteCommonFees :: [QuoteFee]
  , quoteCommonRemuneration :: Remuneration
  , quoteCommonTreatment :: TaxTreatment
  , quoteCommonRenewal :: Maybe RenewalRequest
  , quoteCommonInvoice :: Maybe InvoiceRequest
  }

-- | What the broker asks to compare against last year.
data RenewalRequest = RenewalRequest
  { renewalRequestExpiringTiv :: Money
  , renewalRequestExpiringPremium :: Money
  , renewalRequestRenewalTiv :: Money
  , renewalRequestRenewalPremium :: Maybe Money
  , renewalRequestTargetRateChange :: Maybe Percent
  }

-- | What the broker asks for in the way of an invoice.
data InvoiceRequest = InvoiceRequest
  { invoiceRequestClientId :: Text
  , invoiceRequestPlacementId :: Text
  , invoiceRequestInsured :: Text
  , invoiceRequestInception :: Day
  , invoiceRequestExpiry :: Day
  , invoiceRequestInternal :: Bool
  , invoiceRequestFormat :: Text
  }

-- | Read fees, remuneration, tax, renewal and invoice from the request.
readQuoteCommon :: Object -> Parser QuoteCommon
readQuoteCommon obj = do
  fees <- listAt obj "fees" readFee
  remunerationValue <- obj .:? "remuneration"
  remuneration <- maybe (pure RemunerationBrokerage) readRemuneration remunerationValue
  taxValue <- obj .:? "tax"
  treatment <- maybe (pure NoSurplusLinesTax) readTax taxValue
  renewalGiven <- obj .:? "renewal"
  renewal <- traverse readRenewal renewalGiven
  invoiceValue <- obj .:? "invoice"
  invoice <- traverse readInvoice invoiceValue
  pure (QuoteCommon fees remuneration treatment renewal invoice)

-- | A fee line: name, amount, whether it attracts tax, and who it is for.
readFee :: Value -> Parser QuoteFee
readFee =
  withObject "fee" $ \obj -> do
    name <- obj .: "name"
    amount <- moneyAt obj "amount"
    taxable <- fromMaybe True <$> obj .:? "taxable"
    payeeWord <- fromMaybe "broker" <$> obj .:? "payee"
    market <- obj .:? "market"
    payee <-
      parseWords
        "fee payee"
        [ ("broker", PayeeBroker)
        , ("carrier", PayeeCarrier)
        , ("mga", PayeeMga)
        , ("carrierMarket", PayeeCarrierMarket (fromMaybe "" market))
        ]
        payeeWord
    refuse QuoteProblem (mkQuoteFee name amount taxable payee)

-- | How the broker is paid.
readRemuneration :: Value -> Parser Remuneration
readRemuneration =
  withObject "remuneration" $ \obj -> do
    kind <- fromMaybe "brokerage" <$> obj .:? "type"
    choice <-
      parseWords
        "remuneration type"
        [("brokerage", 'b'), ("capped", 'c'), ("fee", 'f')]
        kind
    case choice of
      'c' -> do
        cap <- moneyAt obj "cap"
        refuse PricingProblem (mkCappedBrokerage cap)
      'f' -> do
        fee <- moneyAt obj "fee"
        refuse PricingProblem (mkFee fee)
      _ -> pure RemunerationBrokerage

-- | Whether surplus lines tax applies, and for which state and date.
readTax :: Value -> Parser TaxTreatment
readTax =
  withObject "tax" $ \obj -> do
    kind <- fromMaybe "none" <$> obj .:? "type"
    choice <- parseWords "tax type" [("none", False), ("surplusLines", True)] kind
    if not choice
      then pure NoSurplusLinesTax
      else do
        homeWord <- obj .: "homeState"
        home <- refuse TaxProblem (mkStateCode homeWord)
        overrideWord <- obj .:? "filingStateOverride"
        override <- traverse (refuse TaxProblem . mkStateCode) overrideWord
        inception <- obj .: "inception"
        pure (SurplusLinesTaxed defaultTaxTable (PlacementTaxState home override) inception)

-- | A renewal comparison request.
readRenewal :: Value -> Parser RenewalRequest
readRenewal =
  withObject "renewal" $ \obj -> do
    expiringTivAmount <- moneyAt obj "expiringTiv"
    expiringPremiumAmount <- moneyAt obj "expiringPremium"
    renewalTivAmount <- moneyAt obj "renewalTiv"
    renewalPremiumAmount <- optMoneyAt obj "renewalPremium"
    target <- optPercentAt obj "targetRateChange"
    pure (RenewalRequest expiringTivAmount expiringPremiumAmount renewalTivAmount renewalPremiumAmount target)

-- | An invoice request.
readInvoice :: Value -> Parser InvoiceRequest
readInvoice =
  withObject "invoice" $ \obj -> do
    clientId <- obj .: "clientId"
    placementId <- obj .: "placementId"
    insured <- obj .: "insured"
    inception <- obj .: "inception"
    expiry <- obj .: "expiry"
    internal <- fromMaybe False <$> obj .:? "includeInternalRemittance"
    format <- fromMaybe "both" <$> obj .:? "format"
    _ <- parseWords "invoice format" [("html", ()), ("markdown", ()), ("both", ())] format
    pure (InvoiceRequest clientId placementId insured inception expiry internal format)

-- | The reply for a worked quote: the summary, then the optional renewal
-- comparison and invoice documents.
finishQuote :: QuoteCommon -> QuoteSummary -> Either [Text] Value
finishQuote common summary = do
  comparison <- renewalComparison (quoteCommonRenewal common) summary
  invoiceReply <- invoiceDocuments common summary comparison
  Right
    ( okWith
        ( [ "quote" .= quoteValue summary
          , "reconciles" .= quoteReconciles summary
          ]
            ++ ["renewal" .= renewalValue found | Just found <- [comparison]]
            ++ ["invoice" .= found | Just found <- [invoiceReply]]
        )
    )

-- | Work out the renewal comparison against this quote's premium.
renewalComparison :: Maybe RenewalRequest -> QuoteSummary -> Either [Text] (Maybe RenewalComparison)
renewalComparison Nothing _ = Right Nothing
renewalComparison (Just request) summary = do
  let currency = quoteCurrency summary
      renewalPremiumAmount = fromMaybe (quoteGrossPlacedPremium summary) (renewalRequestRenewalPremium request)
  expiring <-
    engineRefusal
      RenewalProblem
      (mkExpiringTerms currency (renewalRequestExpiringTiv request) (renewalRequestExpiringPremium request))
  renewal <-
    engineRefusal
      RenewalProblem
      (mkRenewalTerms currency (renewalRequestRenewalTiv request) renewalPremiumAmount)
  analysis <- engineRefusal RenewalProblem (analyseRenewal expiring renewal)
  target <- case renewalRequestTargetRateChange request of
    Nothing -> Right Nothing
    Just change -> do
      premium <-
        engineRefusal
          RenewalProblem
          (targetRenewalPremium expiring (renewalRequestRenewalTiv request) change)
      Right (Just premium)
  Right (Just (RenewalComparison analysis target))

-- | The invoice documents asked for, if any.
invoiceDocuments :: QuoteCommon -> QuoteSummary -> Maybe RenewalComparison -> Either [Text] (Maybe Value)
invoiceDocuments common summary comparison =
  case quoteCommonInvoice common of
    Nothing -> Right Nothing
    Just request -> do
      header <-
        engineRefusal
          InvoiceProblem
          ( mkPlacementHeader
              (ClientId (invoiceRequestClientId request))
              (PlacementId (invoiceRequestPlacementId request))
              (invoiceRequestInsured request)
              (invoiceRequestInception request)
              (invoiceRequestExpiry request)
              (quoteCommonRemuneration common)
          )
      input <-
        engineRefusal
          InvoiceProblem
          (mkInvoiceInput header summary comparison (invoiceRequestInternal request))
      let wantHtml = invoiceRequestFormat request `elem` ["html", "both"]
          wantMarkdown = invoiceRequestFormat request `elem` ["markdown", "both"]
      Right
        ( Just
            ( object
                ( ["html" .= renderQuoteInvoiceHtml input | wantHtml]
                    ++ ["markdown" .= renderQuoteInvoiceMarkdown input | wantMarkdown]
                    ++ ["includesInternalRemittance" .= invoiceRequestInternal request]
                )
            )
        )

-- ---------------------------------------------------------------------------
-- POST /api/quote/calculate

-- | Work out a whole quote from MRCs, fees, tax and remuneration.
quoteCalculateHandler :: Handler
quoteCalculateHandler request = do
  (mrcs, common) <- readRequest readQuoteRequest request
  summary <- engineRefusal QuoteProblem (buildQuote (mkQuoteInput mrcs (quoteCommonFees common) (quoteCommonRemuneration common) (quoteCommonTreatment common)))
  finishQuote common summary

-- | The MRCs, with the lines on each signed as of the asked-for day.
readQuoteRequest :: Value -> Parser ([QuoteMrc], QuoteCommon)
readQuoteRequest =
  withObject "request" $ \obj -> do
    asOfGiven <- obj .:? "asOf"
    common <- readQuoteCommon obj
    asOf <- case asOfGiven of
      Just day -> pure day
      Nothing ->
        case quoteCommonTreatment common of
          SurplusLinesTaxed _ _ inception -> pure inception
          NoSurplusLinesTax ->
            case quoteCommonInvoice common of
              Just invoice -> pure (invoiceRequestInception invoice)
              Nothing -> fail "'asOf' is required: the day the lines are signed as of."
    currencyWord <- obj .: "currency"
    currency <- parseCurrencyWord currencyWord
    mrcs <- requiredListAt obj "mrcs" (readMrc asOf currency)
    pure (mrcs, common)

-- | One MRC: its premium and brokerage, the lines on it and, optionally, the layer it covers.
readMrc :: Day -> Currency -> Value -> Parser QuoteMrc
readMrc asOf defaultCurrency =
  withObject "mrc" $ \obj -> do
    mrcIdText' <- obj .: "id"
    currencyWord <- obj .:? "currency"
    currency <- maybe (pure defaultCurrency) parseCurrencyWord currencyWord
    premium <- moneyAt obj "premium"
    brokerage <- shareAt obj "brokeragePercent"
    terms <- refuse PricingProblem (mkMrcTerms premium brokerage)
    marketLines <- requiredListAt obj "lines" (readLine asOf)
    layerValue' <- obj .:? "layer"
    layer <- traverse readLayer layerValue'
    let base = mkQuoteMrc (MrcId mrcIdText') currency (placeMrc terms marketLines)
    pure (maybe base (`withMrcLayer` base) layer)

-- | The whole quote as the reply shows it.
quoteValue :: QuoteSummary -> Value
quoteValue summary =
  object
    [ "currency" .= currencyCode (quoteCurrency summary)
    , "mrcPremiums" .= [object ["mrc" .= mrcIdText mrc, "premium" .= moneyValue premium] | (mrc, premium) <- quoteMrcPremiums summary]
    , "mrcLayerFigures"
        .= [ object
               [ "mrc" .= mrcIdText (mrcFiguresMrc figures)
               , "effectiveLimit" .= maybeMoneyValue (mrcFiguresEffectiveLimit figures)
               , "rateOnLine" .= fmap percentValue (mrcFiguresRateOnLine figures)
               ]
           | figures <- quoteMrcLayerFigures summary
           ]
    , "grossPlacedPremium" .= moneyValue (quoteGrossPlacedPremium summary)
    , "fees" .= map feeValue (quoteFees summary)
    , "totalFees" .= moneyValue (quoteTotalFees summary)
    , "feesToBroker" .= moneyValue (quoteFeesToBroker summary)
    , "feesToCarriers" .= moneyValue (quoteFeesToCarriers summary)
    , "feesToMga" .= moneyValue (quoteFeesToMga summary)
    , "taxableFees" .= moneyValue (quoteTaxableFees summary)
    , "taxStatement" .= fmap taxStatementValue (quoteTaxStatement summary)
    , "totalTaxes" .= moneyValue (quoteTotalTaxes summary)
    , "remunerationFee" .= moneyValue (quoteRemunerationFee summary)
    , "grossTotalPayable" .= moneyValue (quoteGrossTotalPayable summary)
    , "brokerage" .= moneyValue (quoteBrokerage summary)
    , "brokerEarnings" .= moneyValue (quoteBrokerEarnings summary)
    , "netPremiumToMarkets" .= moneyValue (quoteNetPremiumToMarkets summary)
    , "netPayableToMarkets" .= moneyValue (quoteNetPayableToMarkets summary)
    , "netPayableToMga" .= moneyValue (quoteNetPayableToMga summary)
    , "marketShares"
        .= [ object
               [ "market" .= marketShareMarket share
               , "premium" .= moneyValue (marketSharePremium share)
               , "brokerage" .= moneyValue (marketShareBrokerage share)
               ]
           | share <- quoteMarketShares summary
           ]
    , "carrierNets"
        .= [ object
               [ "market" .= carrierNetMarket net
               , "grossPremium" .= moneyValue (carrierNetGrossPremium net)
               , "uncappedBrokerage" .= moneyValue (carrierNetUncappedBrokerage net)
               , "brokerageKept" .= moneyValue (carrierNetBrokerageKept net)
               , "premium" .= moneyValue (carrierNetPremium net)
               , "attributedFees" .= moneyValue (carrierNetAttributedFees net)
               , "netPayable" .= moneyValue (carrierNetPayable net)
               ]
           | net <- quoteCarrierNets summary
           ]
    , "unattributedCarrierFees" .= moneyValue (quoteUnattributedCarrierFees summary)
    ]

-- | One fee line.
feeValue :: QuoteFee -> Value
feeValue fee =
  object
    [ "name" .= quoteFeeName fee
    , "amount" .= moneyValue (quoteFeeAmount fee)
    , "taxable" .= quoteFeeTaxable fee
    , "payee" .= feePayeeLabel (quoteFeePayee fee)
    , "market"
        .= case quoteFeePayee fee of
          PayeeCarrierMarket market -> Just market
          _ -> Nothing
    ]

-- | The surplus lines tax statement.
taxStatementValue :: TaxStatement -> Value
taxStatementValue statement =
  object
    [ "state" .= stateCodeText (taxStatementState statement)
    , "applicableDate" .= taxStatementApplicableDate statement
    , "scheduleEffectiveFrom" .= taxStatementScheduleEffectiveFrom statement
    , "grossPremium" .= moneyValue (taxStatementGrossPremium statement)
    , "taxableFees" .= moneyValue (taxStatementTaxableFees statement)
    , "lines"
        .= [ object
               [ "name" .= taxLineName line
               , "kind" .= T.pack (show (taxLineKind line))
               , "basis" .= taxableBasisLabel (taxLineBasis line)
               , "base" .= moneyValue (taxLineBase line)
               , "rate" .= percentValue (taxLineRate line)
               , "amount" .= moneyValue (taxLineAmount line)
               ]
           | line <- taxStatementLines statement
           ]
    , "total" .= moneyValue (taxStatementTotal statement)
    ]

-- | The renewal comparison.
renewalValue :: RenewalComparison -> Value
renewalValue comparison =
  let analysis = renewalComparisonAnalysis comparison
   in object
        [ "expiringPremium" .= moneyValue (analysisExpiringPremium analysis)
        , "renewalPremium" .= moneyValue (analysisRenewalPremium analysis)
        , "expiringRate" .= percentValue (analysisExpiringRate analysis)
        , "renewalRate" .= percentValue (analysisRenewalRate analysis)
        , "flatRatePremium" .= moneyValue (analysisFlatRatePremium analysis)
        , "pureRateChange" .= percentValue (analysisPureRateChange analysis)
        , "grossPremiumChange" .= percentValue (analysisGrossPremiumChange analysis)
        , "exposureDelta" .= moneyValue (analysisExposureDelta analysis)
        , "rateDelta" .= moneyValue (analysisRateDelta analysis)
        , "reconciles" .= renewalReconciles analysis
        , "targetPremium" .= maybeMoneyValue (renewalComparisonTargetPremium comparison)
        , "targetVariance" .= maybeMoneyValue (targetVariance comparison)
        ]

-- ---------------------------------------------------------------------------
-- POST /api/quote/from-inforce

-- | Work out a quote from MRCs as they now stand in force.
quoteFromInForceHandler :: Handler
quoteFromInForceHandler request = do
  (mrcs, common) <- readRequest readInForceRequest request
  summary <-
    engineRefusal
      QuoteInForceProblem
      (buildQuoteFromInForce mrcs (quoteCommonFees common) (quoteCommonRemuneration common) (quoteCommonTreatment common))
  finishQuote common summary

-- | The in-force MRCs, with the layer type each one covers.
readInForceRequest :: Value -> Parser ([(LayerType, MrcInForce)], QuoteCommon)
readInForceRequest =
  withObject "request" $ \obj -> do
    common <- readQuoteCommon obj
    mrcs <- requiredListAt obj "mrcs" readInForceMrc
    pure (mrcs, common)

-- | One MRC in force: its layer, premium as bound, endorsements and bound lines.
readInForceMrc :: Value -> Parser (LayerType, MrcInForce)
readInForceMrc =
  withObject "mrc" $ \obj -> do
    mrcIdText' <- obj .: "id"
    currency <- obj .: "currency" >>= parseCurrencyWord
    kind <- obj .: "layerType" >>= parseLayerTypeWord
    limit <- moneyAt obj "limit"
    attachment <- moneyAtOr obj "attachment"
    sliceShare <- fromMaybe (Percent 100) <$> optShareAt obj "sliceShare"
    layer0 <- refuse LayerProblem (mkLayer kind limit attachment)
    layer <- refuse LayerProblem (setLayerSliceShare sliceShare layer0)
    premiumAtHundred <- moneyAt obj "premiumAtHundredAsBound"
    premiumAsBound <- moneyAt obj "premiumAsBound"
    endorsement <- moneyAtOr obj "endorsementPremium"
    earningsAsBound <- moneyAtOr obj "earningsAsBound"
    earningsNow <- fromMaybe earningsAsBound <$> optMoneyAt obj "earnings"
    expiry <- obj .:? "expiry"
    cancelledFrom <- obj .:? "cancelledFrom"
    inForceLinesRead <- requiredListAt obj "lines" readInForceLine
    let boundShares = [lineInForceShare found | found <- inForceLinesRead, lineInForceStanding found == LineBound]
    pure
      ( kind
      , MrcInForce
          { inForceMrc = MrcId mrcIdText'
          , inForceCurrency = currency
          , inForceLimit = limit
          , inForceSliceShare = sliceShare
          , inForceEffectiveLimit = effectiveLayerLimit layer
          , inForceAttachment = attachment
          , inForceExpiry = expiry
          , inForceCancelledFrom = cancelledFrom
          , inForcePremiumAtHundredAsBound = premiumAtHundred
          , inForcePremiumAsBound = premiumAsBound
          , inForceEndorsementPremium = endorsement
          , inForcePremium = addMoney premiumAsBound endorsement
          , inForceEarningsAsBound = earningsAsBound
          , inForceEarnings = earningsNow
          , inForceLines = inForceLinesRead
          , inForceTotalShare = sumPercent boundShares
          , inForceNotFullyPlacedSince = Nothing
          , inForceAgreedCount = 0
          }
      )

-- | One line in force: market, role, share and whether it is still on risk.
readInForceLine :: Value -> Parser LineInForce
readInForceLine =
  withObject "line" $ \obj -> do
    market <- obj .: "market"
    role <- obj .: "role" >>= parseRole
    share <- shareAt obj "share"
    standingWord <- fromMaybe "bound" <$> obj .:? "standing"
    standing <-
      parseWords
        "line standing"
        [("bound", LineBound), ("cancelled", LineCancelled), ("ended", LineEnded)]
        standingWord
    identifier <- fromMaybe market <$> obj .:? "id"
    from <- obj .:? "from"
    to <- obj .:? "to"
    pure
      LineInForce
        { lineInForceId = LineId identifier
        , lineInForceMarket = market
        , lineInForceRole = role
        , lineInForceShare = share
        , lineInForceStanding = standing
        , lineInForceFrom = from
        , lineInForceTo = to
        }

-- ---------------------------------------------------------------------------
-- POST /api/claims/recover

-- | Run an occurrence through deductibles, sublimits, the tower and the markets.
claimsRecoverHandler :: Handler
claimsRecoverHandler request = do
  occurrence <- readRequest readOccurrence request
  result <- engineRefusal ClaimProblem (recoverOccurrence occurrence)
  Right
    ( okWith
        [ "claim" .= claimValue result
        , "reconciles" .= claimReconciles result
        ]
    )

-- | Read the whole occurrence.
readOccurrence :: Value -> Parser OccurrenceInput
readOccurrence =
  withObject "request" $ \obj -> do
    currency <- obj .: "currency" >>= parseCurrencyWord
    dateOfLoss <- obj .: "dateOfLoss"
    inception <- obj .: "policyInception"
    expiry <- obj .: "policyExpiry"
    wordingWord <- fromMaybe "highestDeductibleApplies" <$> obj .:? "deductibleWording"
    wording <-
      parseWords
        "deductible wording"
        [ ("highestDeductibleApplies", HighestDeductibleApplies)
        , ("separatePerPeril", SeparatePerPerilDeductible)
        ]
        wordingWord
    exposures <- requiredListAt obj "exposures" readExposure
    perilLosses <- requiredListAt obj "perilLosses" readPerilLoss
    cover <- obj .: "cover" >>= readCover
    periodUse <- maybe (pure startPolicyPeriod) readPeriodUse =<< obj .:? "periodUse"
    tower <- requiredListAt obj "tower" (readTowerLayer dateOfLoss)
    pure
      OccurrenceInput
        { occurrenceInputAccountCurrency = currency
        , occurrenceInputDateOfLoss = dateOfLoss
        , occurrenceInputPolicyInception = inception
        , occurrenceInputPolicyExpiry = expiry
        , occurrenceInputDeductibleWording = wording
        , occurrenceInputExposures = exposures
        , occurrenceInputPerilLosses = perilLosses
        , occurrenceInputPerilCover = cover
        , occurrenceInputPeriodUse = periodUse
        , occurrenceInputTower = tower
        }

-- | A location's insured values.
readExposure :: Value -> Parser LocationExposure
readExposure =
  withObject "exposure" $ \obj -> do
    name <- obj .: "location"
    building <- moneyAtOr obj "building"
    bpp <- moneyAtOr obj "bpp"
    timeElement <- moneyAtOr obj "timeElement"
    refuse DeductibleProblem (mkLocationExposure name building bpp timeElement)

-- | A location's loss.
readLoss :: Value -> Parser LocationLoss
readLoss =
  withObject "loss" $ \obj -> do
    name <- obj .: "location"
    building <- moneyAtOr obj "building"
    bpp <- moneyAtOr obj "bpp"
    timeElement <- moneyAtOr obj "timeElement"
    refuse DeductibleProblem (mkLocationLoss name building bpp timeElement)

-- | One peril's deductible and loss.
readPerilLoss :: Value -> Parser PerilLoss
readPerilLoss =
  withObject "perilLoss" $ \obj -> do
    peril <- obj .: "peril" >>= parsePerilWord
    rule <- obj .: "deductible" >>= readDeductible peril
    losses <- requiredListAt obj "losses" readLoss
    pure (PerilLoss peril rule losses)

-- | A flat or percentage deductible.
readDeductible :: Peril -> Value -> Parser DeductibleRule
readDeductible peril =
  withObject "deductible" $ \obj -> do
    kindWord <- obj .: "type"
    isPercentage <- parseWords "deductible type" [("flat", False), ("percentage", True)] kindWord
    if not isPercentage
      then do
        amount <- moneyAt obj "amount"
        refuse DeductibleProblem (mkFlatRule peril amount)
      else do
        percent <- percentAt obj "percent"
        baseWord <- fromMaybe "individualUnit" <$> obj .:? "base"
        base <-
          parseWords
            "percentage base"
            [ ("individualUnit", BaseIndividualUnitValue)
            , ("combinedLocationTiv", BaseCombinedLocationTiv)
            ]
            baseWord
        minimumAmount <- optMoneyAt obj "minimum"
        maximumAmount <- optMoneyAt obj "maximum"
        scopeWord <- fromMaybe "perUnitLocation" <$> obj .:? "capScope"
        scope <-
          parseWords
            "cap scope"
            [("perUnitLocation", CapPerUnitLocation), ("perOccurrence", CapPerOccurrence)]
            scopeWord
        refuse DeductibleProblem (mkPercentageRule peril percent base minimumAmount maximumAmount scope)

-- | The programme limit, perils' sublimits and overall policy aggregate.
readCover :: Value -> Parser PerilCover
readCover =
  withObject "cover" $ \obj -> do
    limit <- moneyAt obj "programmeLimit"
    sublimits <- listAt obj "sublimits" readSublimit
    aggregate <- optMoneyAt obj "overallPolicyAggregate"
    cover <- refuse PerilProblem (mkPerilCover limit sublimits)
    case aggregate of
      Nothing -> pure cover
      Just amount -> refuse PerilProblem (withOverallPolicyAggregate amount cover)

-- | One peril sublimit, per occurrence or annual aggregate.
readSublimit :: Value -> Parser Sublimit
readSublimit =
  withObject "sublimit" $ \obj -> do
    peril <- obj .: "peril" >>= parsePerilWord
    basisWord <- obj .: "basis"
    basis <-
      parseWords
        "sublimit basis"
        [("perOccurrence", SublimitPerOccurrence), ("annualAggregate", SublimitAnnualAggregate)]
        basisWord
    amount <- moneyAt obj "amount"
    refuse PerilProblem (mkSublimit peril basis amount)

-- | What earlier claims in the same policy period have already eroded.
readPeriodUse :: Value -> Parser PolicyPeriodUse
readPeriodUse =
  withObject "periodUse" $ \obj -> do
    annual <- listAt obj "annualAggregateUsed" readAggregateUsed
    overall <- moneyAtOr obj "overallUsed"
    refuse PerilProblem (restorePolicyPeriodUse annual overall)

-- | One peril's annual aggregate used so far.
readAggregateUsed :: Value -> Parser (Peril, Money)
readAggregateUsed =
  withObject "aggregateUsed" $ \obj -> do
    peril <- obj .: "peril" >>= parsePerilWord
    used <- moneyAt obj "used"
    pure (peril, used)

-- | One layer of the tower with its signed lines.
readTowerLayer :: Day -> Value -> Parser TowerLayer
readTowerLayer dateOfLoss =
  withObject "towerLayer" $ \obj -> do
    layer <- obj .: "layer" >>= readLayer
    marketLines <- requiredListAt obj "lines" (readLine dateOfLoss)
    refuse ClaimProblem (mkTowerLayer layer marketLines)

-- | The whole claim result as the reply shows it.
claimValue :: ClaimResult -> Value
claimValue result =
  object
    [ "grossLoss" .= moneyValue (claimResultGrossLoss result)
    , "deductibleBorne" .= moneyValue (claimResultDeductibleBorne result)
    , "netAfterDeductible" .= moneyValue (claimResultNetAfterDeductible result)
    , "sublimitCappedReduction" .= moneyValue (claimResultSublimitCappedReduction result)
    , "overallAggregateReduction" .= moneyValue (claimResultOverallAggregateReduction result)
    , "limitedBy" .= recoveryLimitText (claimResultLimitedBy result)
    , "totalInsuredRecovery" .= moneyValue (claimResultTotalInsuredRecovery result)
    , "layers" .= map layerRecoveryValue (claimResultLayers result)
    , "uninsuredExcess" .= moneyValue (claimResultUninsuredExcess result)
    , "unplacedRetention" .= moneyValue (claimResultUnplacedRetention result)
    , "totalMarketRecovery" .= moneyValue (claimResultTotalMarketRecovery result)
    , "marketTotals" .= [object ["market" .= market, "amount" .= moneyValue amount] | (market, amount) <- claimResultMarketTotals result]
    , "periodUse" .= periodUseValue (claimResultPeriodUse result)
    , "perils" .= map perilOutcomeValue (claimResultPerilBreakdown result)
    , "warnings" .= map claimWarningText (claimResultWarnings result)
    ]

-- | One layer's recovery and its split across markets.
layerRecoveryValue :: LayerRecovery -> Value
layerRecoveryValue recovery =
  object
    [ "layer" .= layerValue (layerRecoveryLayer recovery)
    , "amount" .= moneyValue (layerRecoveryAmount recovery)
    , "unplaced" .= moneyValue (layerRecoveryUnplaced recovery)
    , "markets"
        .= [ object
               [ "market" .= marketRecoveryMarket market
               , "signed" .= percentValue (marketRecoverySigned market)
               , "amount" .= moneyValue (marketRecoveryAmount market)
               ]
           | market <- layerRecoveryMarkets recovery
           ]
    ]

-- | One peril's part of the waterfall.
perilOutcomeValue :: PerilOutcome -> Value
perilOutcomeValue outcome =
  object
    [ "peril" .= perilLabel (perilOutcomePeril outcome)
    , "grossLoss" .= moneyValue (perilOutcomeGrossLoss outcome)
    , "deductibleBorne" .= moneyValue (perilOutcomeDeductibleBorne outcome)
    , "netAfterDeductible" .= moneyValue (perilOutcomeNetAfterDeductible outcome)
    , "sublimitCappedReduction" .= moneyValue (perilOutcomeSublimitCappedReduction outcome)
    , "limitedBy" .= recoveryLimitText (perilOutcomeLimitedBy outcome)
    , "recovery" .= moneyValue (perilOutcomeRecovery outcome)
    , "deductibleLines"
        .= [ object
               [ "location" .= deductibleLineLocation line
               , "unit" .= deductibleUnitLabel (deductibleLineUnit line)
               , "loss" .= moneyValue (deductibleLineLoss line)
               , "base" .= moneyValue (deductibleLineBase line)
               , "percentAmount" .= moneyValue (deductibleLinePercentAmount line)
               , "afterCaps" .= moneyValue (deductibleLineAfterCaps line)
               , "applied" .= maybeMoneyValue (deductibleLineApplied line)
               ]
           | line <- outcomeLines (perilOutcomeDeductibleDetail outcome)
           ]
    ]

-- | What is left to erode in the policy period, to send back with the next claim.
periodUseValue :: PolicyPeriodUse -> Value
periodUseValue use =
  object
    [ "annualAggregateUsed"
        .= [ object ["peril" .= perilLabel peril, "used" .= moneyValue (aggregateUsed peril use)]
           | peril <- allPerils
           , aggregateUsed peril use /= zeroMoney
           ]
    , "overallUsed" .= moneyValue (overallAggregateUsed use)
    ]

-- | What held the recovery down.
recoveryLimitText :: RecoveryLimit -> Text
recoveryLimitText limit =
  case limit of
    NotLimited -> "notLimited"
    LimitedByProgrammeLimit -> "programmeLimit"
    LimitedByOccurrenceSublimit -> "occurrenceSublimit"
    LimitedByAggregateSublimit -> "aggregateSublimit"
    LimitedByOverallPolicyAggregate -> "overallPolicyAggregate"

-- | A claim warning in plain English.
claimWarningText :: ClaimWarning -> Text
claimWarningText warning =
  case warning of
    LayerNotFullySigned attachment limit signedShare ->
      "The layer "
        <> renderMoney limit
        <> " xs "
        <> renderMoney attachment
        <> " is signed to only "
        <> renderPercent signedShare
        <> ", so the unsigned part of its loss is retained."
