{-# LANGUAGE OverloadedStrings #-}

-- | The command-line entry point. It holds no business logic: all of that
-- lives in the library under "Workbench". It reads where to listen from the
-- environment and starts the HTTP server.
--
-- * @PORT@         - the port to listen on (default 8080)
-- * @HOST@         - the address to listen on (default 127.0.0.1, this machine only)
-- * @ACCESS_CODE@  - when set, every /api route needs this code in the
--                    X-Access-Code header (or as a Bearer token)
-- * @CORS_ORIGINS@ - comma-separated web origins allowed to call the engine
--                    from a browser (default: any)
module Main (main) where

import qualified Data.ByteString.Char8 as ByteString
import Data.Maybe (fromMaybe)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)
import Workbench.Api (ApiSettings (..), defaultApiSettings, runApi)

-- | Read the settings from the environment and run the server.
main :: IO ()
main = do
  portText <- lookupEnv "PORT"
  hostText <- lookupEnv "HOST"
  originsText <- lookupEnv "CORS_ORIGINS"
  codeText <- lookupEnv "ACCESS_CODE"
  accessCode <-
    case codeText of
      Nothing -> pure Nothing
      Just text ->
        if all (`elem` (" \t\r\n" :: String)) text
          then do
            hPutStrLn stderr "ACCESS_CODE is set but empty. Give it a value, or leave it unset to run without an access code."
            exitFailure
          else pure (Just (ByteString.pack text))
  let fallback = defaultApiSettings
  port <- case portText of
    Nothing -> pure (apiSettingsPort fallback)
    Just text ->
      case readMaybe text of
        Just found | found > 0 && found < (65536 :: Int) -> pure found
        _ -> do
          hPutStrLn stderr ("PORT must be a number from 1 to 65535, not '" ++ text ++ "'. Using " ++ show (apiSettingsPort fallback) ++ ".")
          pure (apiSettingsPort fallback)
  let origins =
        case originsText of
          Nothing -> apiSettingsCorsOrigins fallback
          Just text -> Just (filter (not . ByteString.null) (map (ByteString.strip) (ByteString.split ',' (ByteString.pack text))))
      settings =
        ApiSettings
          { apiSettingsHost = fromMaybe (apiSettingsHost fallback) hostText
          , apiSettingsPort = port
          , apiSettingsCorsOrigins = origins
          , apiSettingsAccessCode = accessCode
          }
  hPutStrLn stderr ("Broker Workbench engine listening on " ++ apiSettingsHost settings ++ ":" ++ show port ++ (if accessCode == Nothing then " (no access code)" else " (access code required)"))
  runApi settings
