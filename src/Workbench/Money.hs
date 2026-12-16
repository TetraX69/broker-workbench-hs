{-# LANGUAGE OverloadedStrings #-}

-- | Money and percentages for the Broker Workbench.
--
-- Insurance view: every limit, premium, deductible and TIV figure is exact to
-- the cent. We never use floating point for these, because a slip that reads
-- $1,000,000.00 must still add up to $1,000,000.00 after being split between
-- carriers. Both 'Money' and 'Percent' wrap 'Scientific', which is an exact
-- decimal number.
--
-- Percentages are held as "percent points": @Percent 25@ means 25%, not 0.25.
-- This matches the figures in the specification's expected-results tables.
module Workbench.Money
  ( -- * Types
    Money (..)
  , Percent (..)
  , MoneyError (..)
    -- * Arithmetic
  , zeroMoney
  , addMoney
  , subtractMoney
  , sumMoney
  , absoluteMoney
  , moneyTimesPercent
  , roundToCents
  , roundRationalToCents
  , roundPercentToFourPlaces
  , sumPercent
  , splitMoney
  , isWithinTolerance
    -- * Percentages
  , mkPercent
    -- * Reading numbers from text
  , parseDecimal
  , parseLooseDecimal
  , parseMoney
  , parseMoneyShorthand
    -- * Showing numbers
  , renderMoney
  , renderPercent
  ) where

import Data.Char (digitToInt, isDigit)
import Data.Scientific (FPFormat (Fixed), Scientific, formatScientific, isInteger, scientific)
import Data.Text (Text)
import qualified Data.Text as T

-- | An amount of money with no currency attached. The currency lives on the
-- account, layer or section that owns the amount (see "Workbench.Currency").
newtype Money = Money {moneyAmount :: Scientific}
  deriving (Eq, Ord, Show)

-- | A percentage in percent points: 'Percent' 25 means 25%.
newtype Percent = Percent {percentPoints :: Scientific}
  deriving (Eq, Ord, Show)

-- | Why a number or percentage was refused.
data MoneyError
  = NotANumber Text
  | PercentOutOfRange Scientific
  deriving (Eq, Show)

-- | Zero dollars (or pounds, or euros).
zeroMoney :: Money
zeroMoney = Money 0

-- | Add two amounts.
addMoney :: Money -> Money -> Money
addMoney (Money first) (Money second) = Money (first + second)

-- | Take the second amount away from the first.
subtractMoney :: Money -> Money -> Money
subtractMoney (Money first) (Money second) = Money (first - second)

-- | Add up a list of amounts. An empty list gives zero.
sumMoney :: [Money] -> Money
sumMoney amounts = Money (sum (map moneyAmount amounts))

-- | The size of an amount, ignoring its sign.
absoluteMoney :: Money -> Money
absoluteMoney (Money amount) = Money (abs amount)

-- | Take a percentage of an amount, exactly. For example 25% of 1,000,000 is
-- 250,000. No rounding happens here: call 'roundToCents' where the business
-- rule says to round (for instance on a premium share).
moneyTimesPercent :: Money -> Percent -> Money
moneyTimesPercent (Money amount) (Percent points) =
  Money (amount * points * scientific 1 (-2))

-- | The one rounding rule for the workbench: round to the nearest cent, with
-- exact halves rounded away from zero (so +0.005 becomes +0.01 and -0.005
-- becomes -0.01, which keeps additional and return premiums symmetrical).
roundToCents :: Money -> Money
roundToCents (Money amount) =
  Money (scientific (roundHalfAwayFromZero (toRational amount * 100)) (-2))

-- | The same rounding rule, for an exact fraction that may not be a finite
-- decimal (for example one third of a premium). The result is in cents.
roundRationalToCents :: Rational -> Money
roundRationalToCents fraction =
  Money (scientific (roundHalfAwayFromZero (fraction * 100)) (-2))

-- | The one rounding rule for shares and rates: four decimal places of a
-- percent point (so 26.66666... becomes 26.6667), halves away from zero.
-- Written, signed and order shares and rates on line all round this way.
roundPercentToFourPlaces :: Rational -> Percent
roundPercentToFourPlaces points =
  Percent (scientific (roundHalfAwayFromZero (points * 10000)) (-4))

-- | Add up shares. The result can exceed 100: written lines on a layer are
-- often over-placed (for example 105%), and that is normal, not an error.
sumPercent :: [Percent] -> Percent
sumPercent shares = Percent (sum (map percentPoints shares))

-- | Round an exact fraction to a whole number, halves away from zero.
roundHalfAwayFromZero :: Rational -> Integer
roundHalfAwayFromZero fraction =
  let magnitude = floor (abs fraction + 1 / 2)
   in if fraction < 0 then negate magnitude else magnitude

-- | @isWithinTolerance tolerance first second@ is true when the two amounts
-- differ by no more than the tolerance. Used for "does this total agree with
-- the source figure to within a cent" checks.
isWithinTolerance :: Money -> Money -> Money -> Bool
isWithinTolerance tolerance first second =
  absoluteMoney (subtractMoney first second) <= tolerance

-- | Build a percentage, refusing anything below 0 or above 100.
-- Use this for shares of a layer (written, signed, order, brokerage).
mkPercent :: Scientific -> Either MoneyError Percent
mkPercent points
  | points < 0 = Left (PercentOutOfRange points)
  | points > 100 = Left (PercentOutOfRange points)
  | otherwise = Right (Percent points)

-- | Read a plain decimal number such as @12@, @-3.50@ or @0.075@.
-- Nothing else is accepted: no commas, no symbols, no exponent.
-- The result is exact (no floating point is ever involved).
parseDecimal :: Text -> Maybe Scientific
parseDecimal input = do
  let trimmed = T.strip input
      (isNegative, unsigned) = splitSign trimmed
      (wholeDigits, afterPoint) = T.breakOn "." unsigned
      fractionDigits = T.drop 1 afterPoint
      allDigits = T.append wholeDigits fractionDigits
  if T.null allDigits
    then Nothing
    else
      if T.all isDigit wholeDigits && T.all isDigit fractionDigits
        then do
          let coefficientValue = digitsToInteger allDigits
              signedValue = if isNegative then negate coefficientValue else coefficientValue
          Just (scientific signedValue (negate (T.length fractionDigits)))
        else Nothing

-- | Separate an optional leading minus or plus sign from the rest.
splitSign :: Text -> (Bool, Text)
splitSign text =
  case T.uncons text of
    Just ('-', rest) -> (True, rest)
    Just ('+', rest) -> (False, rest)
    _ -> (False, text)

-- | Turn a string of digits into a whole number.
digitsToInteger :: Text -> Integer
digitsToInteger = T.foldl' addDigit 0
  where
    addDigit :: Integer -> Char -> Integer
    addDigit total digit = total * 10 + toInteger (digitToInt digit)

-- | Read a number the way schedules of values are usually typed: it may carry
-- a currency symbol ($, GBP pound, euro), thousands commas or a percent sign,
-- and an accounting-style negative such as @(1,000)@ is read as -1000.
parseLooseDecimal :: Text -> Maybe Scientific
parseLooseDecimal input =
  let trimmed = T.strip input
      isWrappedInBrackets = T.isPrefixOf "(" trimmed && T.isSuffixOf ")" trimmed
   in if isWrappedInBrackets
        then do
          inner <- parseLooseDecimal (T.dropEnd 1 (T.drop 1 trimmed))
          Just (negate inner)
        else parseDecimal (T.filter (not . isDecoration) trimmed)
  where
    isDecoration :: Char -> Bool
    isDecoration character = character `elem` (",$\163\8364%" :: String)

-- | Read an amount of money typed with symbols and commas.
parseMoney :: Text -> Either MoneyError Money
parseMoney input =
  case parseLooseDecimal input of
    Just amount -> Right (Money amount)
    Nothing -> Left (NotANumber input)

-- | Read an amount typed in broker shorthand: @25m@ is 25,000,000, @750k@ is
-- 750,000, @1.5bn@ is 1,500,000,000. A plain number such as @25,000,000@ is
-- also accepted. An empty entry is refused rather than read as zero.
parseMoneyShorthand :: Text -> Either MoneyError Money
parseMoneyShorthand input =
  case findSuffix (T.toLower (T.strip input)) of
    Just (numberText, multiplier) ->
      case parseLooseDecimal numberText of
        Just amount -> Right (Money (amount * multiplier))
        Nothing -> Left (NotANumber input)
    Nothing -> parseMoney input
  where
    findSuffix :: Text -> Maybe (Text, Scientific)
    findSuffix text = firstJust (map (trySuffix text) shorthandSuffixes)

    trySuffix :: Text -> (Text, Scientific) -> Maybe (Text, Scientific)
    trySuffix text (suffix, multiplier) =
      case T.stripSuffix suffix text of
        Just numberText | not (T.null numberText) -> Just (numberText, multiplier)
        _ -> Nothing

    firstJust :: [Maybe a] -> Maybe a
    firstJust [] = Nothing
    firstJust (Just found : _) = Just found
    firstJust (Nothing : rest) = firstJust rest

-- | The shorthand endings we accept, longest first so "bn" wins over "b".
shorthandSuffixes :: [(Text, Scientific)]
shorthandSuffixes =
  [ ("bn", 1000000000)
  , ("mn", 1000000)
  , ("mm", 1000000)
  , ("b", 1000000000)
  , ("m", 1000000)
  , ("k", 1000)
  ]

-- | Show an amount with exactly two decimals, for example @1234567.50@.
renderMoney :: Money -> Text
renderMoney (Money amount) = T.pack (formatScientific Fixed (Just 2) amount)

-- | Show a percentage without trailing noise, for example @25%@ or @17.5%@.
renderPercent :: Percent -> Text
renderPercent (Percent points) =
  let digits =
        if isInteger points
          then formatScientific Fixed (Just 0) points
          else formatScientific Fixed Nothing points
   in T.append (T.pack digits) "%"

-- | Split an amount across weights, to the cent, exactly. Each part is
-- rounded half up; whatever is left over (or over-allocated) goes to the
-- largest weight, the earliest on a tie.
splitMoney :: forall a. Money -> [(a, Percent)] -> [(a, Money)]
splitMoney amount weighted =
  if null weighted || totalWeight <= 0
    then [(item, zeroMoney) | (item, _) <- weighted]
    else zip items (map centsToMoney finalCents)
  where
    items :: [a]
    items = map fst weighted

    weights :: [Rational]
    weights = [toRational (percentPoints weight) | (_, weight) <- weighted]

    totalWeight :: Rational
    totalWeight = sum weights

    totalCents :: Integer
    totalCents = truncate (toRational (moneyAmount (roundToCents amount)) * 100)

    roundedCents :: [Integer]
    roundedCents = [floor (fromInteger totalCents * weight / totalWeight + 1 / 2) | weight <- weights]

    leftover :: Integer
    leftover = totalCents - sum roundedCents

    biggest :: Int
    biggest = indexOfLargest weights

    finalCents :: [Integer]
    finalCents = [if index == biggest then cents + leftover else cents | (index, cents) <- zip [0 ..] roundedCents]

    centsToMoney :: Integer -> Money
    centsToMoney cents = Money (scientific cents (-2))

-- | The position of the largest value; the earliest wins a tie.
indexOfLargest :: [Rational] -> Int
indexOfLargest values = snd (foldl pick (head' values, 0) (zip [0 ..] values))
  where
    head' :: [Rational] -> Rational
    head' (first : _) = first
    head' [] = 0

    pick :: (Rational, Int) -> (Int, Rational) -> (Rational, Int)
    pick (bestValue, bestIndex) (index, value) =
      if value > bestValue then (value, index) else (bestValue, bestIndex)
