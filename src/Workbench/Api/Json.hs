{-# LANGUAGE OverloadedStrings #-}

-- | Small helpers for reading and writing the engine's JSON.
--
-- In insurance terms: this is the "keying" layer. It turns the figures a
-- broker's screen sends (numbers, dates, words like @"lead"@) into the
-- engine's own types, and turns the engine's answers back into plain JSON.
-- It holds no business rules.
--
-- Money, percentages and rates travel as JSON /numbers/, which aeson reads
-- as exact 'Scientific' values, so no 'Double' is involved anywhere.
module Workbench.Api.Json
  ( -- * Reading
    moneyAt
  , optMoneyAt
  , moneyAtOr
  , percentAt
  , optPercentAt
  , shareAt
  , optShareAt
  , refuse
  , parseWords
  , tidyParseMessage
    -- * Words used in requests
  , parseRole
  , parseFirmness
  , parsePerilWord
  , parseLayerTypeWord
  , parseCurrencyWord
    -- * Writing
  , moneyValue
  , percentValue
  , maybeMoneyValue
  , roleText
  , firmnessText
  , statusText
  , severityText
  , okWith
    -- * Shared readers
  , Handler
  , readRequest
  , engineRefusal
  , listAt
  , requiredListAt
  , readLine
  , lineValue
  , readLayer
  , layerValue
  , channelText
  , readUser
  , userValue
  , parseRoleWord
  , orderCheckValue
  , grantedGrid
  ) where

import Data.Aeson (Object, Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (JSONPathElement (Index, Key), parseEither, (<?>))
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Time (Day)
import Data.Aeson.Types (Parser)
import Data.Char (isAlphaNum, toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Workbench.Currency (Currency, parseCurrencyCode)
import Workbench.Layer
import Workbench.Line
import Workbench.Signing (OrderCheck (..))
import Workbench.Permissions (PermissionGrid, Role (..), User (..), UserId (..), defaultPermissions, roleLabel)
import Workbench.Money (Money (..), Percent (..), mkPercent, zeroMoney)
import Workbench.Peril (Peril (..), allPerils, perilLabel)
import Workbench.Sov.Types (Severity (..))
import Workbench.Validation (ValidationError (..), explain)

-- ---------------------------------------------------------------------------
-- Reading

-- | A required money amount, such as a premium or a limit.
moneyAt :: Object -> Key -> Parser Money
moneyAt obj key = do
  amount <- obj .: key
  pure (Money amount)

-- | An optional money amount: missing or @null@ gives 'Nothing'.
optMoneyAt :: Object -> Key -> Parser (Maybe Money)
optMoneyAt obj key = do
  found <- obj .:? key
  pure (fmap Money found)

-- | A money amount that is nil when it is left out.
moneyAtOr :: Object -> Key -> Parser Money
moneyAtOr obj key = do
  found <- optMoneyAt obj key
  pure (maybe zeroMoney id found)

-- | A percentage or rate in percent points (@25@ means 25%), with no range
-- check: a rate change may be negative.
percentAt :: Object -> Key -> Parser Percent
percentAt obj key = do
  points <- obj .: key
  pure (Percent points)

-- | An optional percentage or rate.
optPercentAt :: Object -> Key -> Parser (Maybe Percent)
optPercentAt obj key = do
  found <- obj .:? key
  pure (fmap Percent found)

-- | A share of a layer or line: 0 to 100 percent points.
shareAt :: Object -> Key -> Parser Percent
shareAt obj key = do
  points <- obj .: key
  refuse MoneyProblem (mkPercent points)

-- | An optional share, 0 to 100 percent points.
optShareAt :: Object -> Key -> Parser (Maybe Percent)
optShareAt obj key = do
  found <- obj .:? key
  case found of
    Nothing -> pure Nothing
    Just points -> do
      share <- refuse MoneyProblem (mkPercent points)
      pure (Just share)

-- | Turn an engine refusal into a parse failure carrying the engine's own
-- plain-English message.
refuse :: (problem -> ValidationError) -> Either problem value -> Parser value
refuse wrap result =
  case result of
    Left problem -> fail (T.unpack (explain (wrap problem)))
    Right value -> pure value

-- | Read a word-valued field through a lookup, failing with the list of
-- accepted words so the broker can see what was expected.
parseWords :: Text -> [(Text, value)] -> Text -> Parser value
parseWords what table word =
  case lookup (squash word) [(squash name, value) | (name, value) <- table] of
    Just value -> pure value
    Nothing ->
      fail
        ( T.unpack
            ( "'" <> word <> "' is not a recognised " <> what <> ". Use one of: "
                <> T.intercalate ", " (map fst table)
                <> "."
            )
        )

-- | Lower-case a word and drop spaces and punctuation, so @"Named Windstorm"@
-- and @"namedWindstorm"@ read the same.
squash :: Text -> Text
squash = T.map toLower . T.filter isAlphaNum

-- | Tidy aeson's own message for a malformed request: drop the library prefix
-- and show where in the request the problem is.
tidyParseMessage :: String -> Text
tidyParseMessage raw =
  let text = T.pack raw
      withoutPrefix = maybe text id (T.stripPrefix "Error in " text)
   in case T.breakOn ": " withoutPrefix of
        (location, rest)
          | not (T.null rest) ->
              let place = T.dropWhile (== '$') location
                  message = T.drop 2 rest
               in if T.null place then message else "At " <> place <> ": " <> message
        _ -> withoutPrefix

-- ---------------------------------------------------------------------------
-- Words used in requests

-- | @lead@ or @follow@.
parseRole :: Text -> Parser LineRole
parseRole = parseWords "line role" [("lead", LeadLine), ("follow", FollowLine)]

-- | @firm@ or @indication@.
parseFirmness :: Text -> Parser Firmness
parseFirmness = parseWords "firmness" [("firm", FirmLine), ("indication", IndicationOnly)]

-- | A peril by its short key or its slip wording.
parsePerilWord :: Text -> Parser Peril
parsePerilWord =
  parseWords "peril" $
    [ ("aop", PerilAllOtherPerils)
    , ("namedWindstorm", PerilNamedWindstorm)
    , ("earthquake", PerilEarthquake)
    , ("flood", PerilFlood)
    , ("convectiveStorm", PerilConvectiveStorm)
    , ("windAndHail", PerilConvectiveStorm)
    ]
      ++ [(perilLabel peril, peril) | peril <- allPerils]

-- | A layer type by its slip wording (@Excess of Loss@) or key.
parseLayerTypeWord :: Text -> Parser LayerType
parseLayerTypeWord word =
  case parseLayerType word of
    Just found -> pure found
    Nothing ->
      parseWords
        "layer type"
        [ ("quotaShare", QuotaShare)
        , ("primary", Primary)
        , ("excessOfLoss", ExcessOfLoss)
        , ("deductibleBuyDown", DeductibleBuyDown)
        ]
        word

-- | A three-letter currency code such as @USD@.
parseCurrencyWord :: Text -> Parser Currency
parseCurrencyWord code =
  case parseCurrencyCode code of
    Just found -> pure found
    Nothing -> fail (T.unpack ("'" <> code <> "' is not a currency this engine handles."))

-- ---------------------------------------------------------------------------
-- Writing

-- | A money amount as an exact JSON number.
moneyValue :: Money -> Value
moneyValue money = Number (moneyAmount money)

-- | A percentage or rate as an exact JSON number in percent points.
percentValue :: Percent -> Value
percentValue percent = Number (percentPoints percent)

-- | A money amount that may be absent.
maybeMoneyValue :: Maybe Money -> Value
maybeMoneyValue = maybe Null moneyValue

-- | The word used for a line's role in replies.
roleText :: LineRole -> Text
roleText role =
  case role of
    LeadLine -> "lead"
    FollowLine -> "follow"

-- | The word used for a line's firmness in replies.
firmnessText :: Firmness -> Text
firmnessText firmness =
  case firmness of
    FirmLine -> "firm"
    IndicationOnly -> "indication"

-- | The word used for a line's status in replies.
statusText :: LineStatus -> Text
statusText status =
  case status of
    StatusWritten -> "written"
    StatusSigned -> "signed"
    StatusBound -> "bound"
    StatusNotTakenUp -> "notTakenUp"
    StatusDeclined -> "declined"
    StatusReplaced -> "replaced"

-- | The word used for how serious a finding is.
severityText :: Severity -> Text
severityText severity =
  case severity of
    SeverityInfo -> "info"
    SeverityReview -> "review"
    SeverityWarning -> "warning"
    SeverityError -> "error"

-- | A successful reply: @{"ok": true, ...}@ with the given fields.
okWith :: [(Key, Value)] -> Value
okWith fields = object (("ok" .= True) : [key .= value | (key, value) <- fields])


-- ---------------------------------------------------------------------------
-- Shared readers

-- | An endpoint: the request body in, plain-English refusals or a reply out.
type Handler = Value -> Either [Text] Value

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
    channelWord <- fromMaybe "typed" <$> obj .:? "channel"
    isApi <- parseWords "line channel" [("typed", False), ("api", True)] channelWord
    started <-
      if isApi
        then
          case validUntil of
            Nothing -> fail "An API line needs 'validUntil': the day the carrier's quote lapses."
            Just day -> refuse LineProblem (mkApiLine market role written day)
        else refuse LineProblem (mkLine market role written)
    withFirmness <- case firmnessWord of
      Nothing -> pure started
      Just word -> do
        firmness <- parseFirmness word
        refuse LineProblem (setFirmness firmness started)
    -- An API line already carries the carrier's valid-until date, and that
    -- term is locked, so the date is only set here for a typed line.
    withDate <- case validUntil of
      Just day | not isApi -> refuse LineProblem (setValidUntil (Just day) withFirmness)
      _ -> pure withFirmness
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
    , "channel" .= channelText (lineChannel line)
    , "declineReason" .= lineDeclineReason line
    ]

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

-- | The word used for a line's channel.
channelText :: LineChannel -> Text
channelText channel =
  case channel of
    ChannelTyped -> "typed"
    ChannelApi -> "api"

-- | Read a user: id, name, role, and whether they are an admin or active.
readUser :: Value -> Parser User
readUser =
  withObject "user" $ \obj -> do
    number <- obj .: "id"
    name <- obj .: "name"
    roleWord <- obj .: "role"
    role <- parseRoleWord roleWord
    admin <- fromMaybe False <$> obj .:? "admin"
    active <- fromMaybe True <$> obj .:? "active"
    pure
      User
        { userId = UserId number
        , userName = name
        , userEmail = ""
        , userRole = role
        , userIsAdmin = admin
        , userIsActive = active
        }

-- | A user's role by the words on the screen.
parseRoleWord :: Text -> Parser Role
parseRoleWord =
  parseWords
    "role"
    [ ("broker", Broker)
    , ("accountExecutive", AccountExecutive)
    , ("accountManager", AccountManager)
    , ("compliance", Compliance)
    , ("readOnly", ReadOnly)
    ]

-- | A user as the reply shows them.
userValue :: User -> Value
userValue user =
  object
    [ "id" .= userIdNumber (userId user)
    , "name" .= userName user
    , "role" .= roleLabel (userRole user)
    ]

-- | The firm's permission grid. The API uses the standard grid; a firm that
-- has edited its grid will need the grid sent in a later step.
grantedGrid :: PermissionGrid
grantedGrid = defaultPermissions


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
