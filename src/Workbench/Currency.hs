{-# LANGUAGE OverloadedStrings #-}

-- | Currency handling for the Broker Workbench.
--
-- Insurance view: the currency is set once on the account (default USD). Every
-- layer and every section of an MRC follows the account currency unless a
-- broker deliberately gives it its own, for example a USD layer on a CAD
-- programme. Nothing is ever converted: if a programme mixes currencies, the
-- totals are shown as "mixed currencies, not converted".
module Workbench.Currency
  ( -- * Currencies
    Currency (..)
  , currencyCode
  , parseCurrencyCode
  , defaultAccountCurrency
    -- * Inheriting and overriding
  , CurrencySetting (..)
  , resolveCurrency
  , chooseCurrency
  , tidyCurrencySetting
  , isOwnCurrency
    -- * Programme totals
  , ProgrammeCurrency (..)
  , programmeCurrency
  ) where

import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T

-- | The currencies the workbench knows about.
data Currency
  = USD
  | GBP
  | EUR
  | CAD
  | AUD
  | JPY
  | CHF
  | SGD
  | HKD
  | NZD
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The three-letter code, for example @"USD"@.
currencyCode :: Currency -> Text
currencyCode currency = T.pack (show currency)

-- | Read a three-letter code (any letter case). Unknown codes give Nothing.
parseCurrencyCode :: Text -> Maybe Currency
parseCurrencyCode code =
  case filter matches [minBound .. maxBound] of
    (found : _) -> Just found
    [] -> Nothing
  where
    wanted :: Text
    wanted = T.toUpper (T.strip code)

    matches :: Currency -> Bool
    matches currency = currencyCode currency == wanted

-- | A new account starts in US dollars.
defaultAccountCurrency :: Currency
defaultAccountCurrency = USD

-- | A layer or section either follows the currency above it (the account for
-- a layer, the layer for a section) or has its own, shown as "own".
data CurrencySetting
  = InheritedCurrency
  | OwnCurrency Currency
  deriving (Eq, Show)

-- | Work out the currency actually in use, given the currency inherited from
-- above and the row's own setting.
resolveCurrency :: Currency -> CurrencySetting -> Currency
resolveCurrency inherited InheritedCurrency = inherited
resolveCurrency _ (OwnCurrency own) = own

-- | The broker picks a currency from a drop-down on a layer or section.
-- Picking the same currency as the one inherited removes the override, so the
-- row goes back to following the account.
chooseCurrency :: Currency -> Currency -> CurrencySetting
chooseCurrency inherited chosen
  | chosen == inherited = InheritedCurrency
  | otherwise = OwnCurrency chosen

-- | After the account currency changes, an old override that now equals the
-- inherited currency is no longer an override, so it is cleared. Rows with a
-- genuinely different currency keep it.
tidyCurrencySetting :: Currency -> CurrencySetting -> CurrencySetting
tidyCurrencySetting _ InheritedCurrency = InheritedCurrency
tidyCurrencySetting inherited (OwnCurrency own) = chooseCurrency inherited own

-- | True for a row marked "own".
isOwnCurrency :: CurrencySetting -> Bool
isOwnCurrency InheritedCurrency = False
isOwnCurrency (OwnCurrency _) = True

-- | What a programme total may say about currency.
data ProgrammeCurrency
  = NoCurrency
  | SingleCurrency Currency
  | MixedCurrencies
  deriving (Eq, Show)

-- | Decide how a programme total is labelled. When the layers are not all in
-- one currency the total is not meaningful and is shown as "mixed currencies,
-- not converted".
programmeCurrency :: [Currency] -> ProgrammeCurrency
programmeCurrency currencies =
  case nub currencies of
    [] -> NoCurrency
    [only] -> SingleCurrency only
    _ -> MixedCurrencies
