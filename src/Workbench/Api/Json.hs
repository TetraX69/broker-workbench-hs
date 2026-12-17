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
  ) where

import Data.Aeson (Object, Value (..), object, (.:), (.:?), (.=))
import Data.Aeson.Key (Key)
import Data.Aeson.Types (Parser)
import Data.Char (isAlphaNum, toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Workbench.Currency (Currency, parseCurrencyCode)
import Workbench.Layer (LayerType (..), parseLayerType)
import Workbench.Line (Firmness (..), LineRole (..), LineStatus (..))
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
