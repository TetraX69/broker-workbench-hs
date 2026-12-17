{-# LANGUAGE OverloadedStrings #-}

-- | The HTTP front door, tested in memory (no network): requests go straight
-- into the WAI application and the replies are read back as JSON.
module ApiSpec (spec) where

import Data.Aeson (Value (..), decode, eitherDecode, encode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TextEncoding
import Network.HTTP.Types (hContentType, methodOptions, methodPost, status200, status400, status404)
import Network.Wai (Application, Request, defaultRequest, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (..), SResponse (..), request, runSession, setPath, srequest)
import Test.Hspec
import Workbench.Api (apiApplication)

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
