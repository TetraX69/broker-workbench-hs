{-# LANGUAGE OverloadedStrings #-}

-- | The access code in front of the API.
--
-- In insurance terms: this is the key to the office door, not a user
-- sign-in. It does not say who is calling, only that the caller holds the
-- shared code. Sign-in replaces it later.
--
-- The code travels in the @X-Access-Code@ header, or as
-- @Authorization: Bearer <code>@. (The prototype kept it in a cookie behind a
-- login page; an API has no page to show, so a header is used instead.)
module Workbench.Api.Access
  ( accessGate
  , sameSecret
  , presentedCode
  , accessRefusal
  ) where

import Data.Aeson (encode, object, (.=))
import Data.Bits (xor, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import Data.Text (Text)
import Network.HTTP.Types (hContentType, methodOptions, status401)
import Network.Wai (Middleware, Request, pathInfo, requestHeaders, requestMethod, responseLBS)

-- | Do two secrets match? The time taken depends only on the longer of the
-- two, not on where they first differ, so a caller cannot find the code a
-- byte at a time by timing the replies.
sameSecret :: ByteString -> ByteString -> Bool
sameSecret given expected =
  lengthGap == 0 && byteGap == 0
  where
    longest :: Int
    longest = max (ByteString.length given) (ByteString.length expected)

    lengthGap :: Int
    lengthGap = ByteString.length given `xor` ByteString.length expected

    byteAt :: ByteString -> Int -> Int
    byteAt text position =
      if position < ByteString.length text
        then fromIntegral (ByteString.index text position)
        else 0

    byteGap :: Int
    byteGap = foldl (\gap position -> gap .|. (byteAt given position `xor` byteAt expected position)) 0 [0 .. longest - 1]

-- | The code the caller sent, if any: the @X-Access-Code@ header first, then
-- a Bearer token.
presentedCode :: Request -> Maybe ByteString
presentedCode request =
  case lookup "X-Access-Code" headers of
    Just code -> Just code
    Nothing ->
      case lookup "Authorization" headers of
        Just value | Just token <- bearerToken value -> Just token
        _ -> Nothing
  where
    headers = requestHeaders request

    bearerToken :: ByteString -> Maybe ByteString
    bearerToken value =
      let (scheme, rest) = Char8.break (== ' ') value
       in if Char8.map toLowerAscii scheme == "bearer" then Just (Char8.strip rest) else Nothing

    toLowerAscii :: Char -> Char
    toLowerAscii character =
      if character >= 'A' && character <= 'Z' then toEnum (fromEnum character + 32) else character

-- | The message of a refusal.
accessRefusal :: Text
accessRefusal = "Invalid or missing access code."

-- | Keep every @/api/...@ route behind the code. @/health@ and anything
-- else stays open, and so does a browser's @OPTIONS@ preflight (which can
-- never carry the code, and is answered by the CORS layer outside this one).
accessGate :: ByteString -> Middleware
accessGate code application request respond =
  if protected request && not (allowed request)
    then
      respond
        ( responseLBS
            status401
            [(hContentType, "application/json; charset=utf-8")]
            (encode (object ["ok" .= False, "errors" .= [accessRefusal]]))
        )
    else application request respond
  where
    allowed :: Request -> Bool
    allowed incoming =
      case presentedCode incoming of
        Just given -> sameSecret given code
        Nothing -> False

    protected :: Request -> Bool
    protected incoming =
      case pathInfo incoming of
        ("api" : _) -> requestMethod incoming /= methodOptions
        _ -> False
