{-# LANGUAGE OverloadedStrings #-}

-- | The HTTP front door, tested in memory (no network): requests go straight
-- into the WAI application and the replies are read back as JSON.
module ApiSpec (spec) where

import Data.Aeson (Value (..), decode, eitherDecode, encode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyBytes
import qualified Data.CaseInsensitive as CI
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TextEncoding
import Network.HTTP.Types (hContentType, methodOptions, methodPost, status200, status400, status401, status404)
import Network.Wai (Application, Request, defaultRequest, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (..), SResponse (..), request, runSession, setPath, srequest)
import Test.Hspec
import Workbench.Api (apiApplication, apiApplicationWith)
import Workbench.Api.Access (sameSecret)

-- ---------------------------------------------------------------------------
-- Helpers

-- | Read a JSON literal written in a test.
jsonOf :: LazyBytes.ByteString -> Value
jsonOf text =
  case eitherDecode text of
    Right found -> found
    Left problem -> error ("test JSON is malformed: " ++ problem)

-- | Post a JSON body to a path of the in-memory application.
postJson :: Application -> LazyBytes.ByteString -> Value -> IO SResponse
postJson application path body = postRaw application path (encode body)

-- | Post raw bytes to a path.
postRaw :: Application -> LazyBytes.ByteString -> LazyBytes.ByteString -> IO SResponse
postRaw application path body = do
  let base = (setPath requestTemplate (LazyBytes.toStrict path)) {requestMethod = methodPost}
  runSession (srequest (SRequest base body)) application

-- | A request that says it carries JSON.
requestTemplate :: Request
requestTemplate = defaultRequest {requestHeaders = [(hContentType, "application/json")]}

-- | Edit the text of a raw request body.
editBody :: Text -> Text -> LazyBytes.ByteString -> LazyBytes.ByteString
editBody old new body =
  LazyBytes.fromStrict
    (TextEncoding.encodeUtf8 (T.replace old new (TextEncoding.decodeUtf8 (LazyBytes.toStrict body))))

-- | The reply body as JSON.
replyJson :: SResponse -> Value
replyJson response =
  case decode (simpleBody response) of
    Just found -> found
    Nothing -> Null

-- | Follow a path of object keys into a JSON value.
at :: [Text] -> Value -> Maybe Value
at [] value = Just value
at (key : rest) (Object fields) =
  case KeyMap.lookup (Key.fromText key) fields of
    Just inner -> at rest inner
    Nothing -> Nothing
at _ _ = Nothing

-- | A number found at a path.
numberAt :: [Text] -> Value -> Maybe Scientific
numberAt path value =
  case at path value of
    Just (Number found) -> Just found
    _ -> Nothing

-- | A text found at a path.
textAt :: [Text] -> Value -> Maybe Text
textAt path value =
  case at path value of
    Just (String found) -> Just found
    _ -> Nothing

-- | A list found at a path.
listAt :: [Text] -> Value -> [Value]
listAt path value =
  case at path value of
    Just (Array items) -> foldr (:) [] items
    _ -> []

-- | The refusal messages of a 400 reply.
errorsOf :: SResponse -> [Text]
errorsOf response =
  [message | String message <- listAt ["errors"] (replyJson response)]

-- | Every refusal comes back as HTTP 400 with @ok: false@ and at least one message.
shouldBeRefusal :: SResponse -> Expectation
shouldBeRefusal response = do
  simpleStatus response `shouldBe` status400
  at ["ok"] (replyJson response) `shouldBe` Just (Bool False)
  errorsOf response `shouldNotBe` []

-- ---------------------------------------------------------------------------
-- Requests

signBody :: Value
signBody =
  jsonOf
    "{\"asOf\":\"2027-01-01\",\"order\":100,\"lines\":[\
    \{\"market\":\"Lead Co\",\"role\":\"lead\",\"written\":60},\
    \{\"market\":\"Follow Co\",\"role\":\"follow\",\"written\":40}]}"

-- | A $25M xs $25M layer, 20% slice, $1M premium, 10% brokerage, FL tax and a fee.
quoteBody :: Value
quoteBody =
  jsonOf
    "{\"currency\":\"USD\",\"asOf\":\"2027-01-01\",\
    \\"mrcs\":[{\"id\":\"MRC-1\",\"premium\":1000000,\"brokeragePercent\":10,\
    \\"layer\":{\"type\":\"Excess of Loss\",\"limit\":25000000,\"attachment\":25000000,\"sliceShare\":20},\
    \\"lines\":[\
    \{\"market\":\"Lead Co\",\"role\":\"lead\",\"written\":60,\"signed\":60},\
    \{\"market\":\"Follow Co\",\"role\":\"follow\",\"written\":40,\"signed\":40}]}],\
    \\"fees\":[{\"name\":\"Broker fee\",\"amount\":10000}],\
    \\"tax\":{\"type\":\"surplusLines\",\"homeState\":\"FL\",\"inception\":\"2027-01-01\"}}"

-- | A $25M primary layer for the claims tests, signed 60/40.
claimBody :: LazyBytes.ByteString -> LazyBytes.ByteString
claimBody periodUse =
  "{\"currency\":\"USD\",\"dateOfLoss\":\"2027-06-01\",\"policyInception\":\"2027-01-01\",\"policyExpiry\":\"2028-01-01\",\
  \\"exposures\":[{\"location\":\"Plant 1\",\"building\":20000000,\"bpp\":5000000,\"timeElement\":5000000}],\
  \\"perilLosses\":[{\"peril\":\"flood\",\
  \\"deductible\":{\"type\":\"flat\",\"amount\":100000},\
  \\"losses\":[{\"location\":\"Plant 1\",\"building\":10000000}]}],\
  \\"cover\":{\"programmeLimit\":25000000,\"sublimits\":[{\"peril\":\"flood\",\"basis\":\"annualAggregate\",\"amount\":12000000}]},\
  \\"tower\":[{\"layer\":{\"type\":\"Primary\",\"limit\":25000000,\"attachment\":0},\
  \\"lines\":[{\"market\":\"Lead Co\",\"role\":\"lead\",\"written\":60,\"signed\":60},\
  \{\"market\":\"Follow Co\",\"role\":\"follow\",\"written\":40,\"signed\":40}]}]"
    <> periodUse
    <> "}"

-- | Wind and flood in one occurrence at one location, with a $250,000 wind
-- deductible and a $100,000 flood deductible. The wording field is spliced in.
multiPerilBody :: LazyBytes.ByteString -> LazyBytes.ByteString
multiPerilBody wording =
  "{\"currency\":\"USD\",\"dateOfLoss\":\"2027-06-01\",\"policyInception\":\"2027-01-01\",\"policyExpiry\":\"2028-01-01\""
    <> wording
    <> ",\"exposures\":[{\"location\":\"Plant 1\",\"building\":20000000,\"bpp\":5000000,\"timeElement\":5000000}],\
       \\"perilLosses\":[\
       \{\"peril\":\"Named Windstorm\",\"deductible\":{\"type\":\"flat\",\"amount\":250000},\"losses\":[{\"location\":\"Plant 1\",\"building\":5000000}]},\
       \{\"peril\":\"flood\",\"deductible\":{\"type\":\"flat\",\"amount\":100000},\"losses\":[{\"location\":\"Plant 1\",\"building\":4000000}]}],\
       \\"cover\":{\"programmeLimit\":25000000},\
       \\"tower\":[{\"layer\":{\"type\":\"Primary\",\"limit\":25000000,\"attachment\":0},\
       \\"lines\":[{\"market\":\"Lead Co\",\"role\":\"lead\",\"written\":100,\"signed\":100}]}]}"

-- | One in-force MRC: $50M band, 30% slice after an endorsement, 600,000 premium at 100%.
inForceBody :: Value
inForceBody =
  jsonOf
    "{\"mrcs\":[{\"id\":\"MRC-1\",\"currency\":\"USD\",\"layerType\":\"Excess of Loss\",\
    \\"limit\":50000000,\"attachment\":0,\"sliceShare\":30,\
    \\"premiumAtHundredAsBound\":600000,\"premiumAsBound\":600000,\"endorsementPremium\":0,\
    \\"lines\":[{\"market\":\"Lead Co\",\"role\":\"lead\",\"share\":60},\
    \{\"market\":\"Follow Co\",\"role\":\"follow\",\"share\":40}]}],\
    \\"remuneration\":{\"type\":\"brokerage\"}}"

-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
  application <- runIO (apiApplication Nothing)
  healthSpec application
  errorShapeSpec application
  sovSpec application
  signSpec application
  quoteSpec application
  inForceSpec application
  claimsSpec application
  finalCheckSpec application
  changeAfterFinalSpec application
  apiReplySpec application
  endorseSpec application
  aliasSpec application
  screeningGuardSpec application
  sameSecretSpec
  accessSpec
  corsSpec

healthSpec :: Application -> Spec
healthSpec application =
  describe "GET /health" $ do
    it "reports ok and the engine version" $ do
      response <- runSession (request (setPath requestTemplate "/health")) application
      simpleStatus response `shouldBe` status200
      textAt ["status"] (replyJson response) `shouldBe` Just "ok"
      textAt ["engineVersion"] (replyJson response) `shouldBe` Just "0.1.0.0"

errorShapeSpec :: Application -> Spec
errorShapeSpec application =
  describe "refusals" $ do
    it "turns a body that is not JSON into a 400 with a plain-English message" $ do
      response <- postRaw application "/api/placement/sign" "this is not json"
      shouldBeRefusal response
      map (T.isInfixOf "not valid JSON") (errorsOf response) `shouldBe` [True]
    it "names the missing field when a required one is left out" $ do
      response <- postJson application "/api/placement/sign" (jsonOf "{\"asOf\":\"2027-01-01\",\"order\":100}")
      shouldBeRefusal response
      map (T.isInfixOf "lines") (errorsOf response) `shouldBe` [True]
    it "answers an unknown path with a 404 in the same shape" $ do
      response <- postRaw application "/api/nothing/here" "{}"
      simpleStatus response `shouldBe` status404
      at ["ok"] (replyJson response) `shouldBe` Just (Bool False)

sovSpec :: Application -> Spec
sovSpec application =
  describe "POST /api/sov/import" $ do
    it "reads CSV text and totals the TIV" $ do
      response <-
        postJson
          application
          "/api/sov/import"
          ( jsonOf
              "{\"csv\":\"Location Name,Address,Building Value,Contents Value,Business Income\\nPlant 1,1 Main St,1000000,500000,250000\\nPlant 2,2 Main St,2000000,0,100000\\n\"}"
          )
      simpleStatus response `shouldBe` status200
      numberAt ["summary", "tiv"] (replyJson response) `shouldBe` Just 3850000
      numberAt ["summary", "locationCount"] (replyJson response) `shouldBe` Just 2
      length (listAt ["locations"] (replyJson response)) `shouldBe` 2
    it "gives the same answer for JSON rows as for the same CSV" $ do
      response <-
        postJson
          application
          "/api/sov/import"
          ( jsonOf
              "{\"rows\":[\
              \{\"Location Name\":\"Plant 1\",\"Address\":\"1 Main St\",\"Building Value\":1000000,\"Contents Value\":500000,\"Business Income\":250000},\
              \{\"Location Name\":\"Plant 2\",\"Address\":\"2 Main St\",\"Building Value\":2000000,\"Contents Value\":0,\"Business Income\":100000}]}"
          )
      simpleStatus response `shouldBe` status200
      numberAt ["summary", "tiv"] (replyJson response) `shouldBe` Just 3850000
    it "keeps cents exact in JSON numbers" $ do
      response <-
        postJson
          application
          "/api/sov/import"
          (jsonOf "{\"rows\":[{\"Location Name\":\"A\",\"Address\":\"1 Main St\",\"Building Value\":1000000.10,\"Contents Value\":0.20,\"Business Income\":0}]}")
      numberAt ["summary", "tiv"] (replyJson response) `shouldBe` Just 1000000.30
    it "keeps commas and quotation marks in a JSON cell inside that cell" $ do
      response <-
        postJson
          application
          "/api/sov/import"
          (jsonOf "{\"rows\":[{\"Location Name\":\"Smith, \\\"North\\\" Plant\",\"Address\":\"1 Main St\",\"Building Value\":100}]}")
      simpleStatus response `shouldBe` status200
      fmap (textAt ["values", "property_name"]) (listAt ["locations"] (replyJson response) `seq` safeFirst (listAt ["locations"] (replyJson response)))
        `shouldBe` Just (Just "Smith, \"North\" Plant")
    it "refuses a request with neither csv nor rows" $ do
      response <- postJson application "/api/sov/import" (jsonOf "{}")
      shouldBeRefusal response
    it "refuses a request with both csv and rows" $ do
      response <- postJson application "/api/sov/import" (jsonOf "{\"csv\":\"a\",\"rows\":[]}")
      shouldBeRefusal response
    it "refuses an empty file in plain English" $ do
      response <- postJson application "/api/sov/import" (jsonOf "{\"csv\":\"\"}")
      shouldBeRefusal response

signSpec :: Application -> Spec
signSpec application =
  describe "POST /api/placement/sign" $ do
    it "signs a 60/40 placement to a 100% order" $ do
      response <- postJson application "/api/placement/sign" signBody
      simpleStatus response `shouldBe` status200
      numberAt ["capacitySecured"] (replyJson response) `shouldBe` Just 100
      textAt ["orderCheck", "status"] (replyJson response) `shouldBe` Just "signedToOrder"
      map (numberAt ["signed"]) (listAt ["lines"] (replyJson response)) `shouldBe` [Just 60, Just 40]
    it "signs down pro rata when the order is smaller than the capacity" $ do
      response <-
        postJson
          application
          "/api/placement/sign"
          (jsonOf "{\"asOf\":\"2027-01-01\",\"order\":50,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":60},{\"market\":\"B\",\"role\":\"follow\",\"written\":40}]}")
      simpleStatus response `shouldBe` status200
      map (numberAt ["signed"]) (listAt ["lines"] (replyJson response)) `shouldBe` [Just 30, Just 20]
    it "refuses an order above 100%" $ do
      response <-
        postJson
          application
          "/api/placement/sign"
          (jsonOf "{\"asOf\":\"2027-01-01\",\"order\":150,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":100}]}")
      shouldBeRefusal response
    it "refuses a line signed above what it wrote" $ do
      response <-
        postJson
          application
          "/api/placement/sign"
          (jsonOf "{\"asOf\":\"2027-01-01\",\"order\":100,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":40,\"signed\":50}]}")
      shouldBeRefusal response
    it "reports each line's role in the reply" $ do
      response <- postJson application "/api/placement/sign" signBody
      map (textAt ["role"]) (listAt ["lines"] (replyJson response)) `shouldBe` [Just "lead", Just "follow"]
    it "refuses a share above 100% and says where in the request it is" $ do
      response <-
        postJson
          application
          "/api/placement/sign"
          (jsonOf "{\"asOf\":\"2027-01-01\",\"order\":100,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":150}]}")
      shouldBeRefusal response
      map (T.isPrefixOf "At ") (errorsOf response) `shouldBe` [True]
      map (T.isInfixOf "lines[0]") (errorsOf response) `shouldBe` [True]
    it "refuses a role it does not recognise and lists the ones it does" $ do
      response <-
        postJson
          application
          "/api/placement/sign"
          (jsonOf "{\"asOf\":\"2027-01-01\",\"order\":100,\"lines\":[{\"market\":\"A\",\"role\":\"boss\",\"written\":40}]}")
      shouldBeRefusal response
      map (T.isInfixOf "lead") (errorsOf response) `shouldBe` [True]

quoteSpec :: Application -> Spec
quoteSpec application =
  describe "POST /api/quote/calculate" $ do
    it "works out the whole quote and reconciles to the cent" $ do
      response <- postJson application "/api/quote/calculate" quoteBody
      simpleStatus response `shouldBe` status200
      let reply = replyJson response
      at ["reconciles"] reply `shouldBe` Just (Bool True)
      numberAt ["quote", "grossPlacedPremium"] reply `shouldBe` Just 1000000
      numberAt ["quote", "totalFees"] reply `shouldBe` Just 10000
      -- FL: 4.94% + 0.06% = 5% of 1,010,000 (premium plus taxable fees).
      numberAt ["quote", "totalTaxes"] reply `shouldBe` Just 50500
      numberAt ["quote", "grossTotalPayable"] reply `shouldBe` Just 1060500
      numberAt ["quote", "taxStatement", "total"] reply `shouldBe` Just 50500
      textAt ["quote", "taxStatement", "state"] reply `shouldBe` Just "FL"
    it "shows the effective limit and rate on line of a 20% slice" $ do
      response <- postJson application "/api/quote/calculate" quoteBody
      let figures = listAt ["quote", "mrcLayerFigures"] (replyJson response)
      map (numberAt ["effectiveLimit"]) figures `shouldBe` [Just 5000000]
      map (numberAt ["rateOnLine"]) figures `shouldBe` [Just 20]
    it "splits the net payable across the two markets" $ do
      response <- postJson application "/api/quote/calculate" quoteBody
      let nets = listAt ["quote", "carrierNets"] (replyJson response)
      map (textAt ["market"]) nets `shouldBe` [Just "Lead Co", Just "Follow Co"]
      -- 1,000,000 less 10% brokerage, 60/40.
      map (numberAt ["netPayable"]) nets `shouldBe` [Just 540000, Just 360000]
    it "refuses to guess the signing day when none can be found" $ do
      response <-
        postJson
          application
          "/api/quote/calculate"
          ( jsonOf
              "{\"currency\":\"USD\",\"mrcs\":[{\"id\":\"MRC-1\",\"premium\":1000,\"brokeragePercent\":10,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":100,\"signed\":100}]}]}"
          )
      shouldBeRefusal response
      map (T.isInfixOf "asOf") (errorsOf response) `shouldBe` [True]
    it "takes the signing day from the tax inception date when asOf is left out" $ do
      response <- postJson application "/api/quote/calculate" (removeField "asOf" quoteBody)
      simpleStatus response `shouldBe` status200
      numberAt ["quote", "grossTotalPayable"] (replyJson response) `shouldBe` Just 1060500
    it "reads a remuneration object with no type as plain brokerage" $ do
      response <- postJson application "/api/quote/calculate" (addField "remuneration" (jsonOf "{}") quoteBody)
      simpleStatus response `shouldBe` status200
      numberAt ["quote", "brokerEarnings"] (replyJson response) `shouldBe` Just 100000
    it "caps the brokerage when asked to" $ do
      response <- postJson application "/api/quote/calculate" (addField "remuneration" (jsonOf "{\"type\":\"capped\",\"cap\":60000}") quoteBody)
      simpleStatus response `shouldBe` status200
      numberAt ["quote", "brokerEarnings"] (replyJson response) `shouldBe` Just 60000
    it "refuses a state with no tax schedule on the inception date" $ do
      response <-
        postJson
          application
          "/api/quote/calculate"
          ( jsonOf
              "{\"currency\":\"USD\",\"asOf\":\"2000-01-01\",\"mrcs\":[{\"id\":\"MRC-1\",\"premium\":1000,\"brokeragePercent\":10,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":100,\"signed\":100}]}],\
              \\"tax\":{\"type\":\"surplusLines\",\"homeState\":\"FL\",\"inception\":\"2000-01-01\"}}"
          )
      shouldBeRefusal response
    it "refuses a state code that does not exist" $ do
      response <-
        postJson
          application
          "/api/quote/calculate"
          ( jsonOf
              "{\"currency\":\"USD\",\"asOf\":\"2027-01-01\",\"mrcs\":[{\"id\":\"MRC-1\",\"premium\":1000,\"brokeragePercent\":10,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":100,\"signed\":100}]}],\
              \\"tax\":{\"type\":\"surplusLines\",\"homeState\":\"Florida\",\"inception\":\"2027-01-01\"}}"
          )
      shouldBeRefusal response
    it "adds a renewal comparison whose parts add back to the renewal premium" $ do
      let withRenewal =
            addField
              "renewal"
              (jsonOf "{\"expiringTiv\":100000000,\"expiringPremium\":900000,\"renewalTiv\":110000000,\"targetRateChange\":-5}")
              quoteBody
      response <- postJson application "/api/quote/calculate" withRenewal
      simpleStatus response `shouldBe` status200
      let renewal = replyJson response
      numberAt ["renewal", "flatRatePremium"] renewal `shouldBe` Just 990000
      at ["renewal", "reconciles"] renewal `shouldBe` Just (Bool True)
      -- 900,000 + exposure change + rate change = 1,000,000.
      fmap sum (sequence [numberAt ["renewal", "expiringPremium"] renewal, numberAt ["renewal", "exposureDelta"] renewal, numberAt ["renewal", "rateDelta"] renewal])
        `shouldBe` numberAt ["renewal", "renewalPremium"] renewal
      numberAt ["renewal", "targetPremium"] renewal `shouldBe` Just 940500
    it "refuses a renewal with no exposure to compare" $ do
      let withRenewal =
            addField
              "renewal"
              (jsonOf "{\"expiringTiv\":0,\"expiringPremium\":900000,\"renewalTiv\":110000000}")
              quoteBody
      response <- postJson application "/api/quote/calculate" withRenewal
      shouldBeRefusal response
    it "returns Markdown and HTML invoices on request, with markup escaped" $ do
      let withInvoice =
            addField
              "invoice"
              (jsonOf "{\"clientId\":\"C1\",\"placementId\":\"P1\",\"insured\":\"Acme <Ltd> & Sons\",\"inception\":\"2027-01-01\",\"expiry\":\"2028-01-01\"}")
              quoteBody
      response <- postJson application "/api/quote/calculate" withInvoice
      simpleStatus response `shouldBe` status200
      let reply = replyJson response
      fmap (T.isInfixOf "$1,060,500.00") (textAt ["invoice", "markdown"] reply) `shouldBe` Just True
      fmap (T.isInfixOf "$1,060,500.00") (textAt ["invoice", "html"] reply) `shouldBe` Just True
      fmap (T.isInfixOf "<Ltd>") (textAt ["invoice", "html"] reply) `shouldBe` Just False
    it "keeps brokerage out of a client invoice and puts it in the internal one" $ do
      let invoiceFor internal =
            addField
              "invoice"
              ( jsonOf
                  ( "{\"clientId\":\"C1\",\"placementId\":\"P1\",\"insured\":\"Acme\",\"inception\":\"2027-01-01\",\"expiry\":\"2028-01-01\",\"format\":\"markdown\",\"includeInternalRemittance\":"
                      <> internal
                      <> "}"
                  )
              )
              quoteBody
      clientReply <- postJson application "/api/quote/calculate" (invoiceFor "false")
      internalReply <- postJson application "/api/quote/calculate" (invoiceFor "true")
      let clientText = textAt ["invoice", "markdown"] (replyJson clientReply)
          internalText = textAt ["invoice", "markdown"] (replyJson internalReply)
      fmap (T.isInfixOf "Lead Co") clientText `shouldBe` Just False
      fmap (T.isInfixOf "Lead Co") internalText `shouldBe` Just True
    it "refuses an invoice whose inception differs from the tax date" $ do
      let withInvoice =
            addField
              "invoice"
              (jsonOf "{\"clientId\":\"C1\",\"placementId\":\"P1\",\"insured\":\"Acme\",\"inception\":\"2027-02-01\",\"expiry\":\"2028-02-01\"}")
              quoteBody
      response <- postJson application "/api/quote/calculate" withInvoice
      shouldBeRefusal response
    it "refuses lines signed to more than one currency's worth of confusion: mixed currencies" $ do
      let mixed =
            jsonOf
              "{\"currency\":\"USD\",\"asOf\":\"2027-01-01\",\"mrcs\":[\
              \{\"id\":\"M1\",\"premium\":1000,\"brokeragePercent\":10,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":100,\"signed\":100}]},\
              \{\"id\":\"M2\",\"currency\":\"GBP\",\"premium\":1000,\"brokeragePercent\":10,\"lines\":[{\"market\":\"A\",\"role\":\"lead\",\"written\":100,\"signed\":100}]}]}"
      response <- postJson application "/api/quote/calculate" mixed
      shouldBeRefusal response

inForceSpec :: Application -> Spec
inForceSpec application =
  describe "POST /api/quote/from-inforce" $ do
    it "quotes an MRC from its in-force figures, with the endorsed slice share" $ do
      response <- postJson application "/api/quote/from-inforce" inForceBody
      simpleStatus response `shouldBe` status200
      let reply = replyJson response
      at ["reconciles"] reply `shouldBe` Just (Bool True)
      numberAt ["quote", "grossPlacedPremium"] reply `shouldBe` Just 600000
      -- 30% of a 50,000,000 band is a 15,000,000 participating limit.
      map (numberAt ["effectiveLimit"]) (listAt ["quote", "mrcLayerFigures"] reply) `shouldBe` [Just 15000000]
      -- 600,000 over 15,000,000 is a 4% rate on line.
      map (numberAt ["rateOnLine"]) (listAt ["quote", "mrcLayerFigures"] reply) `shouldBe` [Just 4]
    it "treats a missing slice share as the whole band" $ do
      let whole = removeFromFirstMrc "sliceShare" inForceBody
      response <- postJson application "/api/quote/from-inforce" whole
      simpleStatus response `shouldBe` status200
      map (numberAt ["effectiveLimit"]) (listAt ["quote", "mrcLayerFigures"] (replyJson response)) `shouldBe` [Just 50000000]
    it "leaves a line that has ended out of the shares paid" $ do
      let withEnded =
            replaceInFirstMrc
              "lines"
              ( jsonOf
                  "[{\"market\":\"Lead Co\",\"role\":\"lead\",\"share\":60},\
                  \{\"market\":\"Follow Co\",\"role\":\"follow\",\"share\":40},\
                  \{\"market\":\"Old Co\",\"role\":\"follow\",\"share\":25,\"standing\":\"ended\"}]"
              )
              inForceBody
      response <- postJson application "/api/quote/from-inforce" withEnded
      simpleStatus response `shouldBe` status200
      map (textAt ["market"]) (listAt ["quote", "carrierNets"] (replyJson response)) `shouldBe` [Just "Lead Co", Just "Follow Co"]
    it "adds an endorsement premium to the premium in force" $ do
      let endorsed = replaceInFirstMrc "endorsementPremium" (Number 60000) inForceBody
      response <- postJson application "/api/quote/from-inforce" endorsed
      simpleStatus response `shouldBe` status200
      numberAt ["quote", "grossPlacedPremium"] (replyJson response) `shouldBe` Just 660000
    it "can return an invoice from the in-force quote" $ do
      let withInvoice =
            addField
              "invoice"
              (jsonOf "{\"clientId\":\"C1\",\"placementId\":\"P1\",\"insured\":\"Acme\",\"inception\":\"2027-01-01\",\"expiry\":\"2028-01-01\",\"format\":\"markdown\"}")
              inForceBody
      response <- postJson application "/api/quote/from-inforce" withInvoice
      simpleStatus response `shouldBe` status200
      fmap (T.isInfixOf "Acme") (textAt ["invoice", "markdown"] (replyJson response)) `shouldBe` Just True
    it "refuses an MRC with no lines in force" $ do
      let noLines = replaceInFirstMrc "lines" (toJSON ([] :: [Value])) inForceBody
      response <- postJson application "/api/quote/from-inforce" noLines
      shouldBeRefusal response
    it "refuses a layer type it does not know" $ do
      let wrong = replaceInFirstMrc "layerType" (String "Sideways") inForceBody
      response <- postJson application "/api/quote/from-inforce" wrong
      shouldBeRefusal response

claimsSpec :: Application -> Spec
claimsSpec application =
  describe "POST /api/claims/recover" $ do
    it "runs a flood loss through deductible, sublimit and the markets" $ do
      response <- postRaw application "/api/claims/recover" (claimBody "")
      simpleStatus response `shouldBe` status200
      let reply = replyJson response
      at ["reconciles"] reply `shouldBe` Just (Bool True)
      numberAt ["claim", "grossLoss"] reply `shouldBe` Just 10000000
      numberAt ["claim", "deductibleBorne"] reply `shouldBe` Just 100000
      -- 9,900,000 after deductible, held to the 12,000,000 flood aggregate: not capped.
      numberAt ["claim", "totalInsuredRecovery"] reply `shouldBe` Just 9900000
      map (numberAt ["amount"]) (listAt ["claim", "marketTotals"] reply) `shouldBe` [Just 5940000, Just 3960000]
      numberAt ["claim", "uninsuredExcess"] reply `shouldBe` Just 0
    it "hands back the eroded aggregate so the next claim can send it in again" $ do
      first <- postRaw application "/api/claims/recover" (claimBody "")
      let used = at ["claim", "periodUse"] (replyJson first)
      fmap (const True) used `shouldBe` Just True
      let periodUse = case used of
            Just found -> ",\"periodUse\":" <> encode found
            Nothing -> ""
      second <- postRaw application "/api/claims/recover" (claimBody periodUse)
      simpleStatus second `shouldBe` status200
      -- 12,000,000 flood aggregate less 9,900,000 already used leaves 2,100,000.
      numberAt ["claim", "totalInsuredRecovery"] (replyJson second) `shouldBe` Just 2100000
      numberAt ["claim", "sublimitCappedReduction"] (replyJson second) `shouldBe` Just 7800000
      at ["reconciles"] (replyJson second) `shouldBe` Just (Bool True)
    it "refuses a date of loss outside the policy period" $ do
      response <- postRaw application "/api/claims/recover" (editBody "2027-06-01" "2029-06-01" (claimBody ""))
      shouldBeRefusal response
    it "refuses a peril it does not recognise" $ do
      response <- postRaw application "/api/claims/recover" (editBody "\"flood\"" "\"meteor\"" (claimBody ""))
      shouldBeRefusal response
    it "takes only the highest deductible when wind and flood strike together, unless told otherwise" $ do
      standard <- postRaw application "/api/claims/recover" (multiPerilBody "")
      separate <- postRaw application "/api/claims/recover" (multiPerilBody ",\"deductibleWording\":\"separatePerPeril\"")
      simpleStatus standard `shouldBe` status200
      -- 9,000,000 gross: the 250,000 wind deductible only, against 8,750,000 recovered.
      numberAt ["claim", "deductibleBorne"] (replyJson standard) `shouldBe` Just 250000
      numberAt ["claim", "totalInsuredRecovery"] (replyJson standard) `shouldBe` Just 8750000
      -- Separate wordings: 250,000 + 100,000.
      numberAt ["claim", "deductibleBorne"] (replyJson separate) `shouldBe` Just 350000
      at ["reconciles"] (replyJson standard) `shouldBe` Just (Bool True)
      at ["reconciles"] (replyJson separate) `shouldBe` Just (Bool True)
    it "keeps the unsigned part of an under-signed layer as a retained loss, with a warning" $ do
      response <- postRaw application "/api/claims/recover" (editBody "\"written\":40,\"signed\":40" "\"written\":40,\"signed\":20" (claimBody ""))
      simpleStatus response `shouldBe` status200
      let reply = replyJson response
      -- 9,900,000 recovered; 60% and 20% are paid, the remaining 20% is retained.
      map (numberAt ["amount"]) (listAt ["claim", "marketTotals"] reply) `shouldBe` [Just 5940000, Just 1980000]
      numberAt ["claim", "unplacedRetention"] reply `shouldBe` Just 1980000
      at ["reconciles"] reply `shouldBe` Just (Bool True)
      fmap (T.isInfixOf "signed to only") (case listAt ["claim", "warnings"] reply of
        (String message : _) -> Just message
        _ -> Nothing) `shouldBe` Just True
    it "applies a percentage deductible per unit at the damaged location" $ do
      let body =
            editBody
              "{\"type\":\"flat\",\"amount\":100000}"
              "{\"type\":\"percentage\",\"percent\":2,\"base\":\"individualUnit\",\"capScope\":\"perUnitLocation\"}"
              (claimBody "")
      response <- postRaw application "/api/claims/recover" body
      simpleStatus response `shouldBe` status200
      -- 2% of the 20,000,000 building value: 400,000.
      numberAt ["claim", "deductibleBorne"] (replyJson response) `shouldBe` Just 400000
      at ["reconciles"] (replyJson response) `shouldBe` Just (Bool True)


-- ---------------------------------------------------------------------------
-- Step 24: governance gates and post-bind

-- | Two firm lines signed 60/40 on a $25M primary layer, as JSON text.
gridLines :: Text
gridLines =
  "\"lines\":[{\"market\":\"Lead Co\",\"role\":\"lead\",\"written\":60,\"signed\":60},\
  \{\"market\":\"Follow Co\",\"role\":\"follow\",\"written\":40,\"signed\":40}]"

-- | The MRC of the governance tests, as JSON text.
gridMrc :: Text
gridMrc =
  "{\"id\":\"MRC-1\",\"layer\":{\"type\":\"Primary\",\"limit\":25000000,\"attachment\":0},\"order\":100," <> gridLines <> "}"

brokerAnn :: Text
brokerAnn = "{\"id\":1,\"name\":\"Ann\",\"role\":\"broker\"}"

managerBo :: Text
managerBo = "{\"id\":2,\"name\":\"Bo\",\"role\":\"accountManager\"}"

-- | Build a request body from text.
bodyText :: Text -> Value
bodyText text = jsonOf (LazyBytes.fromStrict (TextEncoding.encodeUtf8 text))

finalCheckSpec :: Application -> Spec
finalCheckSpec application =
  describe "POST /api/placement/final-check" $ do
    it "says the grid may be marked Final when it is signed to order" $ do
      response <-
        postJson application "/api/placement/final-check" $
          bodyText ("{\"user\":" <> brokerAnn <> ",\"today\":\"2027-01-01\",\"screening\":\"noMatch\",\"mrcs\":[" <> gridMrc <> "]}")
      simpleStatus response `shouldBe` status200
      at ["readyToMarkFinal"] (replyJson response) `shouldBe` Just (Bool True)
      textAt ["mrcs"] (replyJson response) `shouldBe` Nothing
      length (listAt ["mrcs"] (replyJson response)) `shouldBe` 1
    it "gives every blocker at once, not just the first" $ do
      let thin = "{\"id\":\"MRC-2\",\"layer\":{\"type\":\"Primary\",\"limit\":25000000,\"attachment\":0},\"order\":100,\"lines\":[]}"
      response <-
        postJson application "/api/placement/final-check" $
          bodyText ("{\"user\":" <> brokerAnn <> ",\"today\":\"2027-01-01\",\"screening\":\"noMatch\",\"mrcs\":[" <> gridMrc <> "," <> thin <> "]}")
      shouldBeRefusal response
      length (errorsOf response) `shouldSatisfy` (>= 2)
    it "refuses a user whose role may not mark a grid Final" $ do
      response <-
        postJson application "/api/placement/final-check" $
          bodyText ("{\"user\":{\"id\":3,\"name\":\"Ro\",\"role\":\"readOnly\"},\"today\":\"2027-01-01\",\"mrcs\":[" <> gridMrc <> "]}")
      shouldBeRefusal response
      map (T.isInfixOf "cannot do this") (errorsOf response) `shouldBe` [True]
    it "refuses a screening word it does not know, listing the ones it does" $ do
      response <-
        postJson application "/api/placement/final-check" $
          bodyText ("{\"user\":" <> brokerAnn <> ",\"today\":\"2027-01-01\",\"screening\":\"maybe\",\"mrcs\":[" <> gridMrc <> "]}")
      shouldBeRefusal response
      map (T.isInfixOf "noMatch") (errorsOf response) `shouldBe` [True]

changeBody :: Text -> Text -> Text
changeBody reason changes =
  "{\"user\":" <> brokerAnn <> ",\"today\":\"2027-02-01\",\"inception\":\"2027-03-01\",\"mrc\":" <> gridMrc
    <> ",\"reason\":\"" <> reason <> "\",\"changes\":[" <> changes <> "]}"

clearBody :: Text -> Text -> Text
clearBody user note =
  "{\"action\":\"clear\",\"user\":" <> user <> ",\"today\":\"2027-02-02\",\"mrc\":" <> gridMrc
    <> ",\"flag\":{\"by\":1,\"on\":\"2027-02-01\",\"reason\":\"Follow reduces\"},\"note\":\"" <> note <> "\"}"

changeAfterFinalSpec :: Application -> Spec
changeAfterFinalSpec application =
  describe "POST /api/placement/change-after-final" $ do
    let lowerFollow = "{\"type\":\"edit\",\"line\":1,\"edit\":{\"signed\":30}},{\"type\":\"edit\",\"line\":1,\"edit\":{\"written\":30}}"
    it "applies the change, raises the flag and writes the audit entries" $ do
      response <- postJson application "/api/placement/change-after-final" (bodyText (changeBody "Follow reduces" lowerFollow))
      simpleStatus response `shouldBe` status200
      numberAt ["flag", "by"] (replyJson response) `shouldBe` Just 1
      textAt ["flag", "reason"] (replyJson response) `shouldBe` Just "Follow reduces"
      length (listAt ["audit", "entries"] (replyJson response)) `shouldBe` 2
      textAt ["audit", "conditions"] (replyJson response) `shouldBe` Nothing
      numberAt ["lines"] (replyJson response) `shouldBe` Nothing
      fmap (\line -> numberAt ["written"] line) (safeFirst (drop 1 (listAt ["lines"] (replyJson response)))) `shouldBe` Just (Just 30)
      textAt ["orderCheck", "status"] (replyJson response) `shouldBe` Just "orderAboveCapacity"
    it "refuses a change with no reason" $ do
      response <- postJson application "/api/placement/change-after-final" (bodyText (changeBody "" lowerFollow))
      shouldBeRefusal response
      map (T.isInfixOf "needs a reason") (errorsOf response) `shouldBe` [True]
    it "refuses a change that would leave the signed share above the written share" $ do
      response <-
        postJson application "/api/placement/change-after-final" $
          bodyText (changeBody "Follow reduces" "{\"type\":\"edit\",\"line\":1,\"edit\":{\"written\":30}}")
      shouldBeRefusal response
    it "refuses a direct edit to the locked terms of an API line" $ do
      let apiMrc =
            "{\"id\":\"MRC-1\",\"layer\":{\"type\":\"Primary\",\"limit\":25000000,\"attachment\":0},\"order\":100,\
            \\"lines\":[{\"market\":\"Api Co\",\"role\":\"lead\",\"written\":100,\"signed\":100,\"channel\":\"api\",\"validUntil\":\"2027-04-01\"}]}"
          body =
            "{\"user\":" <> brokerAnn <> ",\"today\":\"2027-02-01\",\"inception\":\"2027-03-01\",\"mrc\":" <> apiMrc
              <> ",\"reason\":\"Try it\",\"changes\":[{\"type\":\"edit\",\"line\":0,\"edit\":{\"validUntil\":\"2027-05-01\"}}]}"
      response <- postJson application "/api/placement/change-after-final" (bodyText body)
      shouldBeRefusal response
      map (T.isInfixOf "locked") (errorsOf response) `shouldBe` [True]
    it "will not let the person who made the change clear its flag" $ do
      response <- postJson application "/api/placement/change-after-final" (bodyText (clearBody brokerAnn "Looks right"))
      shouldBeRefusal response
      map (T.isInfixOf "cannot clear the flag") (errorsOf response) `shouldBe` [True]
    it "lets a second user clear the flag, with an audit record" $ do
      response <- postJson application "/api/placement/change-after-final" (bodyText (clearBody managerBo "Looks right"))
      simpleStatus response `shouldBe` status200
      at ["flag"] (replyJson response) `shouldBe` Just Null
      numberAt ["audit", "clearedBy"] (replyJson response) `shouldBe` Just 2
      textAt ["audit", "note"] (replyJson response) `shouldBe` Just "Looks right"
      numberAt ["audit", "flagWas", "by"] (replyJson response) `shouldBe` Just 1
    it "refuses a clearance with a blank review note" $ do
      response <- postJson application "/api/placement/change-after-final" (bodyText (clearBody managerBo "   "))
      shouldBeRefusal response
      map (T.isInfixOf "review note") (errorsOf response) `shouldBe` [True]
    it "refuses a clearance by a role that may not review" $ do
      response <-
        postJson application "/api/placement/change-after-final" $
          bodyText (clearBody "{\"id\":3,\"name\":\"Ro\",\"role\":\"readOnly\"}" "Looks right")
      shouldBeRefusal response

apiLine :: Text
apiLine =
  "{\"market\":\"Api Co\",\"role\":\"lead\",\"written\":60,\"signed\":50,\"channel\":\"api\",\"validUntil\":\"2027-02-01\"}"

apiReplySpec :: Application -> Spec
apiReplySpec application =
  describe "POST /api/placement/api-reply" $ do
    it "caps a signed share that the insurer's lower reply no longer supports, and asks for a re-check" $ do
      response <-
        postJson application "/api/placement/api-reply" $
          bodyText ("{\"asOf\":\"2027-01-01\",\"line\":" <> apiLine <> ",\"reply\":{\"written\":40,\"firmness\":\"firm\",\"validUntil\":\"2027-03-01\"}}")
      simpleStatus response `shouldBe` status200
      numberAt ["line", "written"] (replyJson response) `shouldBe` Just 40
      numberAt ["line", "signed"] (replyJson response) `shouldBe` Just 40
      textAt ["line", "validUntil"] (replyJson response) `shouldBe` Just "2027-03-01"
      at ["needsSigningRecheck"] (replyJson response) `shouldBe` Just (Bool True)
      map (textAt ["type"]) (listAt ["effects"] (replyJson response)) `shouldBe` [Just "signedShareCapped"]
    it "leaves the signed share alone when the reply still covers it" $ do
      response <-
        postJson application "/api/placement/api-reply" $
          bodyText ("{\"asOf\":\"2027-01-01\",\"line\":" <> apiLine <> ",\"reply\":{\"written\":80,\"firmness\":\"firm\",\"validUntil\":\"2027-03-01\"}}")
      simpleStatus response `shouldBe` status200
      numberAt ["line", "signed"] (replyJson response) `shouldBe` Just 50
      at ["needsSigningRecheck"] (replyJson response) `shouldBe` Just (Bool False)
    it "clears the signed share when the insurer downgrades the line to an indication" $ do
      response <-
        postJson application "/api/placement/api-reply" $
          bodyText ("{\"asOf\":\"2027-01-01\",\"line\":" <> apiLine <> ",\"reply\":{\"written\":60,\"firmness\":\"indication\",\"validUntil\":\"2027-03-01\"}}")
      simpleStatus response `shouldBe` status200
      numberAt ["line", "signed"] (replyJson response) `shouldBe` Just 0
      textAt ["line", "firmness"] (replyJson response) `shouldBe` Just "indication"
      at ["needsSigningRecheck"] (replyJson response) `shouldBe` Just (Bool True)
    it "records an electronic decline: declined, no signed share, reason kept" $ do
      response <-
        postJson application "/api/placement/api-reply" $
          bodyText ("{\"asOf\":\"2027-01-01\",\"line\":" <> apiLine <> ",\"decline\":{\"reason\":\"Out of appetite\"}}")
      simpleStatus response `shouldBe` status200
      textAt ["line", "status"] (replyJson response) `shouldBe` Just "declined"
      numberAt ["line", "signed"] (replyJson response) `shouldBe` Just 0
      textAt ["line", "declineReason"] (replyJson response) `shouldBe` Just "Out of appetite"
      at ["needsSigningRecheck"] (replyJson response) `shouldBe` Just (Bool True)
    it "refuses a reply on a typed line" $ do
      response <-
        postJson application "/api/placement/api-reply" $
          bodyText
            "{\"asOf\":\"2027-01-01\",\"line\":{\"market\":\"Typed Co\",\"role\":\"lead\",\"written\":60},\
            \\"reply\":{\"written\":40,\"firmness\":\"firm\",\"validUntil\":\"2027-03-01\"}}"
      shouldBeRefusal response
    it "refuses a decline on a typed line" $ do
      response <-
        postJson application "/api/placement/api-reply" $
          bodyText "{\"asOf\":\"2027-01-01\",\"line\":{\"market\":\"Typed Co\",\"role\":\"lead\",\"written\":60},\"decline\":{}}"
      shouldBeRefusal response
    it "refuses a request that sends both a reply and a decline, or neither" $ do
      both <-
        postJson application "/api/placement/api-reply" $
          bodyText
            ( "{\"asOf\":\"2027-01-01\",\"line\":" <> apiLine
                <> ",\"reply\":{\"written\":40,\"firmness\":\"firm\",\"validUntil\":\"2027-03-01\"},\"decline\":{}}"
            )
      neither <- postJson application "/api/placement/api-reply" (bodyText ("{\"asOf\":\"2027-01-01\",\"line\":" <> apiLine <> "}"))
      shouldBeRefusal both
      shouldBeRefusal neither
    it "refuses an API line with no valid-until date" $ do
      response <-
        postJson application "/api/placement/api-reply" $
          bodyText
            "{\"asOf\":\"2027-01-01\",\"line\":{\"market\":\"Api Co\",\"role\":\"lead\",\"written\":60,\"channel\":\"api\"},\"decline\":{}}"
      shouldBeRefusal response
      map (T.isInfixOf "validUntil") (errorsOf response) `shouldBe` [True]

-- | A bound $25M xs $25M layer, 20% slice, $1M premium for 100%, 60/40 lines.
endorseBody :: Text -> Text
endorseBody steps =
  "{\"placementId\":\"PL-1\",\"today\":\"2027-06-01\",\"inception\":\"2027-01-01\",\"expiry\":\"2027-12-31\",\
  \\"users\":[" <> brokerAnn <> "," <> managerBo <> "],\
  \\"bound\":[{\"id\":\"MRC-1\",\"currency\":\"USD\",\
  \\"layer\":{\"type\":\"Excess of Loss\",\"limit\":25000000,\"attachment\":25000000,\"sliceShare\":20},\
  \\"premium\":1000000,\"brokeragePercent\":10,\
  \\"lines\":[{\"id\":\"L1\",\"market\":\"Lead Co\",\"role\":\"lead\",\"written\":60,\"signed\":60},\
  \{\"id\":\"L2\",\"market\":\"Follow Co\",\"role\":\"follow\",\"written\":40,\"signed\":40}]}],\
  \\"steps\":[" <> steps <> "]}"

-- | The steps that raise and complete a slice-share endorsement from 20% to 30%.
sliceSteps :: Text
sliceSteps =
  "{\"by\":1,\"action\":\"raise\",\"type\":\"limits\",\"description\":\"Raise slice\",\"reason\":\"Client asked\",\
  \\"effective\":\"2027-06-15\",\"mrcs\":[\"MRC-1\"]},\
  \{\"by\":1,\"action\":\"edit\",\"raise\":0,\"mrc\":\"MRC-1\",\"edit\":{\"detail\":{\"sliceShare\":30}}},\
  \{\"by\":1,\"action\":\"edit\",\"raise\":0,\"mrc\":\"MRC-1\",\"edit\":{\"premium\":{\"type\":\"additional\",\"amount\":50000}}},\
  \{\"by\":1,\"action\":\"edit\",\"raise\":0,\"mrc\":\"MRC-1\",\"edit\":{\"basis\":\"leaderOnly\"}},\
  \{\"by\":1,\"action\":\"submit\",\"raise\":0,\"mrc\":\"MRC-1\"}"

-- | The two steps that review it (by someone else) and agree it.
agreeSteps :: Text
agreeSteps =
  ",{\"by\":2,\"action\":\"review\",\"raise\":0,\"mrc\":\"MRC-1\"},\
  \{\"by\":2,\"action\":\"confirm\",\"raise\":0,\"mrc\":\"MRC-1\",\"platform\":\"ppl\"}"

endorseSpec :: Application -> Spec
endorseSpec application =
  describe "POST /api/postbind/endorse" $ do
    it "returns the as-bound figures when there are no steps yet" $ do
      response <- postJson application "/api/postbind/endorse" (bodyText (endorseBody ""))
      simpleStatus response `shouldBe` status200
      numberAt ["period", "premium", "amount"] (replyJson response) `shouldBe` Just 1000000
      fmap (numberAt ["sliceShare"]) (safeFirst (listAt ["mrcs"] (replyJson response))) `shouldBe` Just (Just 20)
      listAt ["tasks"] (replyJson response) `shouldBe` []
    it "signals a peer-review task for a submitted endorsement, naming who may review it" $ do
      response <- postJson application "/api/postbind/endorse" (bodyText (endorseBody sliceSteps))
      simpleStatus response `shouldBe` status200
      map (textAt ["task"]) (listAt ["tasks"] (replyJson response)) `shouldBe` [Just "peerReview"]
      map (listAt ["reviewers"]) (listAt ["tasks"] (replyJson response)) `shouldBe` [[Number 2]]
      -- Nothing is agreed yet, so nothing is in force yet.
      fmap (numberAt ["sliceShare"]) (safeFirst (listAt ["mrcs"] (replyJson response))) `shouldBe` Just (Just 20)
    it "puts an agreed slice-share endorsement into the in-force figures" $ do
      response <- postJson application "/api/postbind/endorse" (bodyText (endorseBody (sliceSteps <> agreeSteps)))
      simpleStatus response `shouldBe` status200
      let figures = safeFirst (listAt ["mrcs"] (replyJson response))
      fmap (numberAt ["sliceShare"]) figures `shouldBe` Just (Just 30)
      fmap (numberAt ["effectiveLimit"]) figures `shouldBe` Just (Just 7500000)
      fmap (numberAt ["endorsementPremium"]) figures `shouldBe` Just (Just 50000)
      fmap (numberAt ["premium"]) figures `shouldBe` Just (Just 1050000)
      fmap (numberAt ["earnings"]) figures `shouldBe` Just (Just 105000)
      numberAt ["period", "agreedEndorsements"] (replyJson response) `shouldBe` Just 1
      listAt ["tasks"] (replyJson response) `shouldBe` []
    it "leaves a user who may not review off the list of reviewers" $ do
      let readOnly = "{\"id\":3,\"name\":\"Ro\",\"role\":\"readOnly\"}"
          body = T.replace (managerBo <> "]") (managerBo <> "," <> readOnly <> "]") (endorseBody sliceSteps)
      response <- postJson application "/api/postbind/endorse" (bodyText body)
      simpleStatus response `shouldBe` status200
      map (listAt ["reviewers"]) (listAt ["tasks"] (replyJson response)) `shouldBe` [[Number 2]]
    it "asks for the agreement to be confirmed once the review is done" $ do
      let reviewOnly = ",{\"by\":2,\"action\":\"review\",\"raise\":0,\"mrc\":\"MRC-1\"}"
      response <- postJson application "/api/postbind/endorse" (bodyText (endorseBody (sliceSteps <> reviewOnly)))
      simpleStatus response `shouldBe` status200
      map (textAt ["task"]) (listAt ["tasks"] (replyJson response)) `shouldBe` [Just "confirmAgreement"]
    it "shows no premium split for an endorsement that is not yet agreed" $ do
      response <- postJson application "/api/postbind/endorse" (bodyText (endorseBody sliceSteps))
      listAt ["premiumSplits"] (replyJson response) `shouldBe` []
    it "dates a step with its own 'on' day when it has one, and today when it has not" $ do
      let datedConfirm = T.replace "\"platform\":\"ppl\"" "\"platform\":\"ppl\",\"on\":\"2027-06-10\"" agreeSteps
      response <- postJson application "/api/postbind/endorse" (bodyText (endorseBody (sliceSteps <> datedConfirm)))
      simpleStatus response `shouldBe` status200
      let endorsements = concatMap (listAt ["endorsements"]) (listAt ["changes"] (replyJson response))
      map (textAt ["reviewedAt"]) endorsements `shouldBe` [Just "2027-06-01"]
      map (textAt ["confirmedAt"]) endorsements `shouldBe` [Just "2027-06-10"]
    it "records the before and after slice share" $ do
      response <- postJson application "/api/postbind/endorse" (bodyText (endorseBody (sliceSteps <> agreeSteps)))
      let history = concatMap (listAt ["history"]) (listAt ["sliceShareHistory"] (replyJson response))
      map (numberAt ["before"]) history `shouldBe` [Just 20]
      map (numberAt ["after"]) history `shouldBe` [Just 30]
    it "splits the additional premium across the lines to the cent" $ do
      response <- postJson application "/api/postbind/endorse" (bodyText (endorseBody (sliceSteps <> agreeSteps)))
      let split = concatMap (listAt ["lines"]) (listAt ["premiumSplits"] (replyJson response))
      map (textAt ["market"]) split `shouldBe` [Just "Lead Co", Just "Follow Co"]
      map (numberAt ["amount"]) split `shouldBe` [Just 30000, Just 20000]
    it "will not let the raiser review their own endorsement, and says which step failed" $ do
      response <-
        postJson application "/api/postbind/endorse" $
          bodyText (endorseBody (sliceSteps <> ",{\"by\":1,\"action\":\"review\",\"raise\":0,\"mrc\":\"MRC-1\"}"))
      shouldBeRefusal response
      map (T.isPrefixOf "Step 6") (errorsOf response) `shouldBe` [True]
    it "refuses a step by a user who is not in the list" $ do
      response <-
        postJson application "/api/postbind/endorse" $
          bodyText (endorseBody "{\"by\":9,\"action\":\"raise\",\"type\":\"wording\",\"description\":\"x\",\"reason\":\"y\",\"effective\":\"2027-06-15\",\"mrcs\":[\"MRC-1\"]}")
      shouldBeRefusal response
      map (T.isInfixOf "no user number 9") (errorsOf response) `shouldBe` [True]
    it "refuses a step that points at a raise that has not happened" $ do
      response <-
        postJson application "/api/postbind/endorse" $
          bodyText (endorseBody "{\"by\":1,\"action\":\"submit\",\"raise\":3,\"mrc\":\"MRC-1\"}")
      shouldBeRefusal response
    it "refuses an action word it does not know, listing the ones it does" $ do
      response <-
        postJson application "/api/postbind/endorse" $
          bodyText (endorseBody "{\"by\":1,\"action\":\"approve\",\"raise\":0,\"mrc\":\"MRC-1\"}")
      shouldBeRefusal response
      map (T.isInfixOf "withdraw") (errorsOf response) `shouldBe` [True]
    it "refuses to raise a change on an MRC that was never bound" $ do
      response <-
        postJson application "/api/postbind/endorse" $
          bodyText (endorseBody "{\"by\":1,\"action\":\"raise\",\"type\":\"wording\",\"description\":\"x\",\"reason\":\"y\",\"effective\":\"2027-06-15\",\"mrcs\":[\"MRC-9\"]}")
      shouldBeRefusal response
    it "feeds straight into /api/quote/from-inforce for an endorsement quote" $ do
      endorsed <- postJson application "/api/postbind/endorse" (bodyText (endorseBody (sliceSteps <> agreeSteps)))
      let quoteRequest =
            Object
              ( KeyMap.fromList
                  [ ("currency", String "USD")
                  , ("asOf", String "2027-06-15")
                  , ("mrcs", toJSON (listAt ["mrcs"] (replyJson endorsed)))
                  , ("tax", jsonOf "{\"type\":\"surplusLines\",\"homeState\":\"FL\",\"inception\":\"2027-01-01\"}")
                  ]
              )
      response <- postJson application "/api/quote/from-inforce" quoteRequest
      simpleStatus response `shouldBe` status200
      numberAt ["quote", "grossPlacedPremium"] (replyJson response) `shouldBe` Just 1050000
      fmap (numberAt ["effectiveLimit"]) (safeFirst (listAt ["quote", "mrcLayerFigures"] (replyJson response))) `shouldBe` Just (Just 7500000)
      -- $1,050,000 on a $7.5M participating limit is a 14% rate on line.
      fmap (numberAt ["rateOnLine"]) (safeFirst (listAt ["quote", "mrcLayerFigures"] (replyJson response))) `shouldBe` Just (Just 14)

-- | The heading "Business Income Value" is read as Business Income.
aliasSpec :: Application -> Spec
aliasSpec application =
  describe "SOV heading aliases" $ do
    it "reads 'Business Income Value' as Business Income" $ do
      response <-
        postJson
          application
          "/api/sov/import"
          ( jsonOf
              "{\"csv\":\"Location Name,Address,Building Value,Contents Value,Business Income Value\\nPlant 1,1 Main St,1000000,500000,250000\\n\"}"
          )
      simpleStatus response `shouldBe` status200
      numberAt ["summary", "tiv"] (replyJson response) `shouldBe` Just 1750000
      length (listAt ["warnings"] (replyJson response)) `shouldBe` 0


-- ---------------------------------------------------------------------------
-- Step 25: the access code and the screening guard

-- | A request to a path of the in-memory application with some headers.
postWith :: Application -> [(CI.CI ByteString.ByteString, ByteString.ByteString)] -> LazyBytes.ByteString -> Value -> IO SResponse
postWith application headers path body = do
  let base =
        (setPath requestTemplate (LazyBytes.toStrict path))
          { requestMethod = methodPost
          , requestHeaders = requestHeaders requestTemplate ++ headers
          }
  runSession (srequest (SRequest base (encode body))) application

-- | A GET with some headers.
getWith :: Application -> [(CI.CI ByteString.ByteString, ByteString.ByteString)] -> ByteString.ByteString -> IO SResponse
getWith application headers path =
  runSession (request ((setPath requestTemplate path) {requestHeaders = requestHeaders requestTemplate ++ headers})) application

screeningGuardSpec :: Application -> Spec
screeningGuardSpec application =
  describe "Mark Final and sanctions screening" $ do
    let finalCheck screening =
          postJson application "/api/placement/final-check" $
            bodyText ("{\"user\":" <> brokerAnn <> ",\"today\":\"2027-01-01\"" <> screening <> ",\"mrcs\":[" <> gridMrc <> "]}")
    it "blocks a placement that has not been screened, in plain English" $ do
      response <- finalCheck ",\"screening\":\"notScreened\""
      shouldBeRefusal response
      map (T.isInfixOf "screening has not been run") (errorsOf response) `shouldBe` [True]
    it "treats a missing screening field as not screened" $ do
      response <- finalCheck ""
      shouldBeRefusal response
      map (T.isInfixOf "screening has not been run") (errorsOf response) `shouldBe` [True]
    it "lets a clear result and a cleared match through" $ do
      clear <- finalCheck ",\"screening\":\"noMatch\""
      cleared <- finalCheck ",\"screening\":\"matchCleared\""
      simpleStatus clear `shouldBe` status200
      simpleStatus cleared `shouldBe` status200
    it "still blocks an open match and a confirmed match" $ do
      open <- finalCheck ",\"screening\":\"potentialMatch\""
      confirmed <- finalCheck ",\"screening\":\"matchConfirmed\""
      shouldBeRefusal open
      shouldBeRefusal confirmed

sameSecretSpec :: Spec
sameSecretSpec =
  describe "comparing access codes" $ do
    it "accepts the same code" $ do
      sameSecret "s3cret" "s3cret" `shouldBe` True
    it "refuses a different code of the same length" $ do
      sameSecret "s3creT" "s3cret" `shouldBe` False
      sameSecret "a3cret" "s3cret" `shouldBe` False
    it "refuses a code that is a prefix of the real one, or longer than it" $ do
      sameSecret "s3cre" "s3cret" `shouldBe` False
      sameSecret "s3crets" "s3cret" `shouldBe` False
    it "refuses an empty code against a real one" $ do
      sameSecret "" "s3cret" `shouldBe` False
    it "refuses a code that differs only by trailing zero bytes" $ do
      sameSecret "s3cret\0" "s3cret" `shouldBe` False

accessSpec :: Spec
accessSpec =
  describe "the access code" $ do
    let code = "s3cret"
        origin = [("Origin", "http://localhost:5173")]
        guarded = runIO (apiApplicationWith Nothing (Just code))
    application <- guarded
    it "refuses an /api request with no code (401, nothing run)" $ do
      response <- postJson application "/api/placement/sign" signBody
      simpleStatus response `shouldBe` status401
      at ["ok"] (replyJson response) `shouldBe` Just (Bool False)
      errorsOf response `shouldBe` ["Invalid or missing access code."]
    it "refuses a wrong code, however close" $ do
      mapM_
        ( \wrong -> do
            response <- postWith application [("X-Access-Code", wrong)] "/api/placement/sign" signBody
            simpleStatus response `shouldBe` status401
            errorsOf response `shouldBe` ["Invalid or missing access code."]
        )
        ["wrong", "s3cre", "s3crets", "S3CRET", ""]
    it "lets the right code through in the X-Access-Code header" $ do
      response <- postWith application [("X-Access-Code", code)] "/api/placement/sign" signBody
      simpleStatus response `shouldBe` status200
      at ["ok"] (replyJson response) `shouldBe` Just (Bool True)
    it "lets the right code through as a Bearer token, in any letter case" $ do
      bearer <- postWith application [("Authorization", "Bearer s3cret")] "/api/placement/sign" signBody
      lower <- postWith application [("Authorization", "bearer s3cret")] "/api/placement/sign" signBody
      simpleStatus bearer `shouldBe` status200
      simpleStatus lower `shouldBe` status200
    it "refuses a wrong Bearer token and a non-Bearer scheme" $ do
      wrong <- postWith application [("Authorization", "Bearer nope")] "/api/placement/sign" signBody
      basic <- postWith application [("Authorization", "Basic s3cret")] "/api/placement/sign" signBody
      simpleStatus wrong `shouldBe` status401
      simpleStatus basic `shouldBe` status401
    it "treats a good code as normal: a bad request is still a 400 with its own message" $ do
      response <- postWith application [("X-Access-Code", code)] "/api/placement/sign" (jsonOf "{\"asOf\":\"2027-01-01\",\"order\":100}")
      shouldBeRefusal response
      map (T.isInfixOf "lines") (errorsOf response) `shouldBe` [True]
    it "protects every /api route, not just one" $ do
      codes <-
        mapM
          (\path -> simpleStatus <$> postJson application path (jsonOf "{}"))
          [ "/api/sov/import"
          , "/api/placement/sign"
          , "/api/quote/calculate"
          , "/api/quote/from-inforce"
          , "/api/claims/recover"
          , "/api/postbind/endorse"
          , "/api/placement/final-check"
          , "/api/placement/change-after-final"
          , "/api/placement/api-reply"
          , "/api/nothing/here"
          ]
      codes `shouldBe` replicate 10 status401
    it "keeps /health open and says the code is switched on, without saying what it is" $ do
      response <- getWith application [] "/health"
      simpleStatus response `shouldBe` status200
      at ["authEnabled"] (replyJson response) `shouldBe` Just (Bool True)
      ByteString.isInfixOf "s3cret" (LazyBytes.toStrict (simpleBody response)) `shouldBe` False
    it "reports no access code when none is set" $ do
      open <- apiApplication Nothing
      response <- getWith open [] "/health"
      at ["authEnabled"] (replyJson response) `shouldBe` Just (Bool False)
    it "answers a browser preflight without a code" $ do
      let preflight =
            (setPath requestTemplate "/api/placement/sign")
              { requestMethod = methodOptions
              , requestHeaders =
                  origin
                    ++ [ ("Access-Control-Request-Method", "POST")
                       , ("Access-Control-Request-Headers", "content-type,x-access-code")
                       ]
              }
      response <- runSession (request preflight) application
      simpleStatus response `shouldBe` status200
      lookup "Access-Control-Allow-Origin" (simpleHeaders response) `shouldNotBe` Nothing
    it "lets the browser send the code header (it is in the allowed request headers)" $ do
      let preflight =
            (setPath requestTemplate "/api/placement/sign")
              { requestMethod = methodOptions
              , requestHeaders =
                  origin
                    ++ [ ("Access-Control-Request-Method", "POST")
                       , ("Access-Control-Request-Headers", "x-access-code")
                       ]
              }
      response <- runSession (request preflight) application
      simpleStatus response `shouldBe` status200
      fmap (T.isInfixOf "x-access-code" . T.toLower . TextEncoding.decodeUtf8) (lookup "Access-Control-Allow-Headers" (simpleHeaders response))
        `shouldBe` Just True
    it "still sends the CORS headers on a 401, so the browser can read the refusal" $ do
      response <- postWith application origin "/api/placement/sign" signBody
      simpleStatus response `shouldBe` status401
      lookup "Access-Control-Allow-Origin" (simpleHeaders response) `shouldNotBe` Nothing
    it "leaves a path outside /api to the normal 404" $ do
      response <- postJson application "/elsewhere" (jsonOf "{}")
      simpleStatus response `shouldBe` status404

corsSpec :: Spec
corsSpec =
  describe "CORS" $ do
    it "answers a browser's preflight request and allows JSON bodies" $ do
      application <- apiApplication Nothing
      let preflight =
            (setPath requestTemplate "/api/quote/calculate")
              { requestMethod = methodOptions
              , requestHeaders =
                  [ ("Origin", "http://localhost:5173")
                  , ("Access-Control-Request-Method", "POST")
                  , ("Access-Control-Request-Headers", "content-type")
                  ]
              }
      response <- runSession (request preflight) application
      simpleStatus response `shouldBe` status200
      lookup "Access-Control-Allow-Origin" (simpleHeaders response) `shouldNotBe` Nothing
      fmap (T.isInfixOf "POST" . TextEncoding.decodeUtf8) (lookup "Access-Control-Allow-Methods" (simpleHeaders response)) `shouldBe` Just True
    it "only allows the origins it was given" $ do
      application <- apiApplication (Just ["http://localhost:5173"])
      let preflight origin =
            (setPath requestTemplate "/api/quote/calculate")
              { requestMethod = methodOptions
              , requestHeaders =
                  [ ("Origin", origin)
                  , ("Access-Control-Request-Method", "POST")
                  , ("Access-Control-Request-Headers", "content-type")
                  ]
              }
      allowed <- runSession (request (preflight "http://localhost:5173")) application
      refused <- runSession (request (preflight "http://evil.example")) application
      lookup "Access-Control-Allow-Origin" (simpleHeaders allowed) `shouldBe` Just "http://localhost:5173"
      lookup "Access-Control-Allow-Origin" (simpleHeaders refused) `shouldBe` Nothing

-- ---------------------------------------------------------------------------
-- JSON editing helpers

-- | Remove a top-level field of a JSON object.
removeField :: Text -> Value -> Value
removeField name (Object fields) = Object (KeyMap.delete (Key.fromText name) fields)
removeField _ other = other

-- | Add (or replace) a top-level field of a JSON object.
addField :: Text -> Value -> Value -> Value
addField name value (Object fields) = Object (KeyMap.insert (Key.fromText name) value fields)
addField _ _ other = other

-- | The first item of a list, if any.
safeFirst :: [Value] -> Maybe Value
safeFirst items =
  case items of
    (found : _) -> Just found
    [] -> Nothing

-- | Remove a field from the first MRC of a request.
removeFromFirstMrc :: Text -> Value -> Value
removeFromFirstMrc name (Object fields) =
  case KeyMap.lookup "mrcs" fields of
    Just (Array mrcs) ->
      case foldr (:) [] mrcs of
        (Object firstMrc : others) ->
          Object (KeyMap.insert "mrcs" (toJSON (Object (KeyMap.delete (Key.fromText name) firstMrc) : others)) fields)
        _ -> Object fields
    _ -> Object fields
removeFromFirstMrc _ other = other

-- | Replace a field on the first MRC of a request.
replaceInFirstMrc :: Text -> Value -> Value -> Value
replaceInFirstMrc name value (Object fields) =
  case KeyMap.lookup "mrcs" fields of
    Just (Array mrcs) ->
      case foldr (:) [] mrcs of
        (firstMrc : others) ->
          Object (KeyMap.insert "mrcs" (toJSON (addField name value firstMrc : others)) fields)
        [] -> Object fields
    _ -> Object fields
replaceInFirstMrc _ _ other = other
