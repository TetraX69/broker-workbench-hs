{-# LANGUAGE OverloadedStrings #-}

-- | Premium, brokerage and earnings for a placement.
--
-- Insurance view, in order of money flowing down the page:
--
-- 1. The /MRC premium/ is the gross premium for the whole layer at 100%. It
--    is the figure of record. Nothing in this module ever changes it.
-- 2. Each carrier's /share premium/ is the MRC premium times its signed share.
-- 3. /Premium placed/ is the MRC premium times the total signed share.
-- 4. /Brokerage/ is each carrier's share premium times the MRC's brokerage %.
-- 5. /Earnings/ are the brokerage, or a fee, or brokerage up to a cap,
--    depending on the account's remuneration type.
--
-- The prototype's "Mark grid Final" overwrote each layer's 100% premium with
-- the premium placed, and its share-premium function then scaled by the
-- signed share a second time. Here premium placed is always /worked out/
-- from the untouched 100% premium, so it cannot be scaled twice.
--
-- Sections of an MRC divide the MRC premium for information only. They are
-- never added up to make a total (see 'checkSectionDivision').
--
-- Taxes, stamping fees and commission on surplus lines business are later
-- extensions and are not part of this module yet.
module Workbench.Pricing
  ( -- * The MRC's terms
    MrcTerms
  , PricingError (..)
  , mkMrcTerms
  , mrcTermsPremium
  , mrcTermsBrokerage
    -- * Share premium
  , sharePremium
  , LineShare (..)
  , MrcPlacement (..)
  , placeMrc
    -- * The whole placement
  , premiumPlaced
  , totalBrokerage
    -- * Earnings
  , Remuneration (..)
  , mkCappedBrokerage
  , mkFee
  , earnings
    -- * Rate on line
  , rateOnLine
  , layerRateOnLine
    -- * Sections
  , DivisionCheck (..)
  , checkSectionDivision
  ) where

import Data.Text (Text)
import Workbench.Currency
import Workbench.Layer
import Workbench.Line
import Workbench.Money

-- | The premium and brokerage of one MRC. Follow lines use the Lead's.
data MrcTerms = MrcTerms
  { mrcTermsStoredPremium :: Money
  , mrcTermsStoredBrokerage :: Percent
  }
  deriving (Eq, Show)

-- | Why pricing input was refused.
data PricingError
  = PremiumCannotBeNegative Money
  | BrokerageOutOfRange MoneyError
  | AmountCannotBeNegative Money
  deriving (Eq, Show)

-- | The MRC premium (gross, at 100%, never negative) and the brokerage
-- percentage (0 to 100).
mkMrcTerms :: Money -> Percent -> Either PricingError MrcTerms
mkMrcTerms premium brokerage
  | premium < zeroMoney = Left (PremiumCannotBeNegative premium)
  | otherwise =
      case mkPercent (percentPoints brokerage) of
        Left problem -> Left (BrokerageOutOfRange problem)
        Right checked -> Right (MrcTerms premium checked)

-- | The gross premium for the whole layer at 100%: the figure of record.
mrcTermsPremium :: MrcTerms -> Money
mrcTermsPremium = mrcTermsStoredPremium

-- | The brokerage percentage for the MRC.
mrcTermsBrokerage :: MrcTerms -> Percent
mrcTermsBrokerage = mrcTermsStoredBrokerage

-- | One carrier's share of the MRC premium: premium times signed share,
-- rounded once to the cent.
sharePremium :: Money -> Percent -> Money
sharePremium premium signed = roundToCents (moneyTimesPercent premium signed)

-- | What one signed line is worth.
data LineShare = LineShare
  { lineShareMarket :: Text
  , lineShareSigned :: Percent
  , lineSharePremium :: Money
  , lineShareBrokerage :: Money
  }
  deriving (Eq, Show)

-- | The result of pricing one MRC at its signed lines.
data MrcPlacement = MrcPlacement
  { mrcPlacementPremiumAtHundred :: Money
  -- ^ The MRC premium, untouched.
  , mrcPlacementSignedTotal :: Percent
  , mrcPlacementPremiumPlaced :: Money
  , mrcPlacementBrokerage :: Money
  , mrcPlacementLines :: [LineShare]
  }
  deriving (Eq, Show)

-- | Price an MRC at the lines that are signed.
--
-- Premium placed is the MRC premium times the /total/ signed share, rounded
-- once. Each carrier's share is rounded to the cent too, and because
-- rounding each carrier can leave the total a cent or two away from premium
-- placed, the largest signed line takes the difference, so the carriers add
-- up exactly to premium placed. (Ties go to the earlier line.)
-- Brokerage is calculated on each carrier's share premium and rounded to the
-- cent; the MRC's brokerage is the sum of the carriers'.
placeMrc :: MrcTerms -> [Line] -> MrcPlacement
placeMrc terms marketLines =
  MrcPlacement
    { mrcPlacementPremiumAtHundred = premium
    , mrcPlacementSignedTotal = totalSigned
    , mrcPlacementPremiumPlaced = placed
    , mrcPlacementBrokerage = sumMoney (map lineShareBrokerage shares)
    , mrcPlacementLines = shares
    }
  where
    premium :: Money
    premium = mrcTermsPremium terms

    signedLines :: [Line]
    signedLines = [line | line <- marketLines, percentPoints (lineSigned line) > 0]

    totalSigned :: Percent
    totalSigned = sumPercent (map lineSigned signedLines)

    placed :: Money
    placed = sharePremium premium totalSigned

    roughShares :: [Money]
    roughShares = [sharePremium premium (lineSigned line) | line <- signedLines]

    leftOver :: Money
    leftOver = subtractMoney placed (sumMoney roughShares)

    adjustedShares :: [Money]
    adjustedShares =
      case indexOfLargest (map lineSigned signedLines) of
        Nothing -> roughShares
        Just target ->
          [ if position == target then addMoney share leftOver else share
          | (position, share) <- zip [0 :: Int ..] roughShares
          ]

    shares :: [LineShare]
    shares =
      [ LineShare
          { lineShareMarket = lineMarket line
          , lineShareSigned = lineSigned line
          , lineSharePremium = share
          , lineShareBrokerage = roundToCents (moneyTimesPercent share (mrcTermsBrokerage terms))
          }
      | (line, share) <- zip signedLines adjustedShares
      ]

-- | The position of the largest share; the earliest one if there is a tie.
indexOfLargest :: [Percent] -> Maybe Int
indexOfLargest [] = Nothing
indexOfLargest (first : rest) = Just (snd (foldl pick (first, 0) (zip rest [1 ..])))
  where
    pick :: (Percent, Int) -> (Percent, Int) -> (Percent, Int)
    pick best challenger =
      if fst challenger > fst best then challenger else best

-- | Premium placed on the whole placement: the sum of each MRC's premium
-- placed. Read from MRC premiums and signed lines, never from sections.
premiumPlaced :: [MrcPlacement] -> Money
premiumPlaced placements = sumMoney (map mrcPlacementPremiumPlaced placements)

-- | Brokerage on the whole placement, before any fee or cap.
totalBrokerage :: [MrcPlacement] -> Money
totalBrokerage placements = sumMoney (map mrcPlacementBrokerage placements)

-- | How the broker is paid on the account.
data Remuneration
  = RemunerationBrokerage
  -- ^ Brokerage as a percentage of premium.
  | RemunerationCapped Money
  -- ^ Brokerage, but not more than the cap.
  | RemunerationFee Money
  -- ^ A fee in place of brokerage.
  deriving (Eq, Show)

-- | Capped brokerage with a cap that is not negative.
mkCappedBrokerage :: Money -> Either PricingError Remuneration
mkCappedBrokerage cap
  | cap < zeroMoney = Left (AmountCannotBeNegative cap)
  | otherwise = Right (RemunerationCapped cap)

-- | A fee that is not negative.
mkFee :: Money -> Either PricingError Remuneration
mkFee fee
  | fee < zeroMoney = Left (AmountCannotBeNegative fee)
  | otherwise = Right (RemunerationFee fee)

-- | What the broker earns, given the account's remuneration type and the
-- brokerage on the placement: brokerage as is, brokerage up to the cap, or
-- the fee instead of brokerage.
earnings :: Remuneration -> Money -> Money
earnings remuneration brokerage =
  case remuneration of
    RemunerationBrokerage -> brokerage
    RemunerationCapped cap -> min brokerage cap
    RemunerationFee fee -> fee

-- | Rate on line: premium as a percentage of the limit, to four places
-- (for example 1.2000 means 1.2%). Nothing if the limit is zero.
rateOnLine :: Money -> Money -> Maybe Percent
rateOnLine premium limit
  | limit <= zeroMoney = Nothing
  | otherwise =
      Just (roundPercentToFourPlaces (toRational (moneyAmount premium) * 100 / toRational (moneyAmount limit)))

-- | Rate on line for a layer: the premium for the layer's participating slice
-- over the limit it participates in ('effectiveLayerLimit'). A 20% Quota Share
-- across 50,000,000 with a premium of 200,000 is 200,000 over 10,000,000, which
-- is 2%, not 0.4%. A layer at 100% is just premium over limit.
layerRateOnLine :: Money -> Layer -> Maybe Percent
layerRateOnLine premium layer = rateOnLine premium (effectiveLayerLimit layer)

-- | Do the sections add up to the MRC premium? Information only: a
-- difference is an amber note and never stops anything.
data DivisionCheck
  = DivisionNotChecked
  -- ^ A section is in a different currency from the MRC: not compared.
  | DivisionAgrees
  | DivisionDifference Money
  -- ^ MRC premium minus the sections allocated.
  deriving (Eq, Show)

-- | Compare the section premiums with the MRC premium. With a single
-- section, the section follows the MRC premium, so it always agrees.
-- If any section is in a different currency, no comparison is made
-- ("mixed currencies, not converted").
checkSectionDivision :: Currency -> Money -> [(Currency, Money)] -> DivisionCheck
checkSectionDivision mrcCurrency mrcPremium sections
  | any ((/= mrcCurrency) . fst) sections = DivisionNotChecked
  | length sections <= 1 = DivisionAgrees
  | difference == zeroMoney = DivisionAgrees
  | otherwise = DivisionDifference difference
  where
    difference :: Money
    difference = subtractMoney mrcPremium (sumMoney (map snd sections))
