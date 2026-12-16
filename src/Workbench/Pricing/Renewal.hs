{-# LANGUAGE OverloadedStrings #-}

-- | Renewal pricing and rate-change analytics (spec 5.12, Marketing sheet).
--
-- Insurance view. A renewal is compared with last year's placement. The
-- invoice can move for two very different reasons, and a broker has to
-- separate them when talking to the client:
--
-- * /Exposure/: the schedule grew or shrank, so the same rate buys a bigger
--   or smaller premium.
-- * /Rate/: the market charges more or less for each $100 of values.
--
-- The bridge between the two is the /flat-rate premium/: last year's premium
-- scaled up or down by the change in TIV, with the rate left alone. It is the
-- prototype's "Target Premium" column before the target rate change is added.
--
-- > expiring premium  --exposure change-->  flat-rate premium  --rate change-->  renewal premium
--
-- Rates are quoted per $100 of TIV and shown to four decimal places. All
-- the arithmetic is exact; only the final figures are rounded (premiums to
-- the cent, percentages to four places, both half away from zero), and the
-- rate change is worked from the premiums, never from the rounded rates.
module Workbench.Pricing.Renewal
  ( -- * Last year
    ExpiringTerms
  , RenewalError (..)
  , mkExpiringTerms
  , expiringCurrency
  , expiringTiv
  , expiringPremium
    -- * This year
  , RenewalTerms
  , mkRenewalTerms
  , renewalCurrency
  , renewalTiv
  , renewalPremium
    -- * Before there is a quote
  , flatRatePremium
  , targetRenewalPremium
    -- * Rate change analysis
  , RenewalAnalysis (..)
  , analyseRenewal
  , renewalReconciles
  ) where

import Data.Scientific (Scientific)
import Workbench.Currency
import Workbench.Money

-- | Why a renewal could not be analysed.
data RenewalError
  = ExpiringTivNotPositive Money
  | RenewalTivNotPositive Money
  | ExpiringPremiumNotPositive Money
  | RenewalPremiumNegative Money
  | RenewalCurrencyMismatch Currency Currency
  -- ^ Expiring currency, then renewal currency. Nothing is converted.
  | TargetChangeBelowMinus100 Percent
  | FlatRatePremiumIsNil
  -- ^ Last year's premium is so small against its TIV that the flat-rate
  --   premium rounds to nothing, so a percentage change cannot be worked out.
  deriving (Eq, Show)

-- | Last year's placement: currency, TIV and premium placed.
data ExpiringTerms = ExpiringTerms
  { expiringTermsCurrency :: Currency
  , expiringTermsTiv :: Money
  , expiringTermsPremium :: Money
  }
  deriving (Eq, Show)

-- | This year's placement: currency, TIV and premium placed.
data RenewalTerms = RenewalTerms
  { renewalTermsCurrency :: Currency
  , renewalTermsTiv :: Money
  , renewalTermsPremium :: Money
  }
  deriving (Eq, Show)

-- | Record last year's terms. TIV and premium must both be above nil,
-- because every comparison divides by them.
mkExpiringTerms :: Currency -> Money -> Money -> Either RenewalError ExpiringTerms
mkExpiringTerms currency tiv premium = do
  checkPositive ExpiringTivNotPositive tiv
  checkPositive ExpiringPremiumNotPositive premium
  Right (ExpiringTerms currency tiv premium)

-- | Record this year's terms. The TIV must be above nil; the premium may be
-- nil but never negative.
mkRenewalTerms :: Currency -> Money -> Money -> Either RenewalError RenewalTerms
mkRenewalTerms currency tiv premium = do
  checkPositive RenewalTivNotPositive tiv
  if premium < zeroMoney
    then Left (RenewalPremiumNegative premium)
    else Right (RenewalTerms currency tiv premium)

-- | Refuse an amount that is nil or negative.
checkPositive :: (Money -> RenewalError) -> Money -> Either RenewalError ()
checkPositive problem amount =
  if amount <= zeroMoney then Left (problem amount) else Right ()

expiringCurrency :: ExpiringTerms -> Currency
expiringCurrency = expiringTermsCurrency

expiringTiv :: ExpiringTerms -> Money
expiringTiv = expiringTermsTiv

expiringPremium :: ExpiringTerms -> Money
expiringPremium = expiringTermsPremium

renewalCurrency :: RenewalTerms -> Currency
renewalCurrency = renewalTermsCurrency

renewalTiv :: RenewalTerms -> Money
renewalTiv = renewalTermsTiv

renewalPremium :: RenewalTerms -> Money
renewalPremium = renewalTermsPremium

-- | Last year's premium moved only by the change in TIV, rounded to the
-- cent. It answers "what would the same rate cost on this year's values?".
-- The renewal TIV is checked here so it can be used before any quote exists.
flatRatePremium :: ExpiringTerms -> Money -> Either RenewalError Money
flatRatePremium expiring newTiv = do
  checkPositive RenewalTivNotPositive newTiv
  Right (flatRateOf expiring newTiv)

-- | The flat-rate premium moved by the broker's target rate change, for
-- example -15% gives 0.85 times the flat-rate premium. The target can be
-- positive or negative but cannot take the premium below nil.
targetRenewalPremium :: ExpiringTerms -> Money -> Percent -> Either RenewalError Money
targetRenewalPremium expiring newTiv target = do
  flat <- flatRatePremium expiring newTiv
  if percentPoints target < -100
    then Left (TargetChangeBelowMinus100 target)
    else
      Right
        ( roundRationalToCents
            (rationalOf flat * (1 + toRational (percentPoints target) / 100))
        )

-- | The unrounded-input arithmetic behind 'flatRatePremium'. The caller has
-- already checked that the TIVs are above nil.
flatRateOf :: ExpiringTerms -> Money -> Money
flatRateOf expiring newTiv =
  let scaled =
        toRational (moneyAmount (expiringTermsPremium expiring))
          * toRational (moneyAmount newTiv)
          / toRational (moneyAmount (expiringTermsTiv expiring))
   in roundRationalToCents scaled

-- | Everything the Marketing sheet's expiring and year-on-year columns show.
data RenewalAnalysis = RenewalAnalysis
  { analysisExpiringPremium :: Money
  , analysisRenewalPremium :: Money
  , analysisExpiringRate :: Percent
  -- ^ Premium per $100 of TIV last year, four decimal places.
  , analysisRenewalRate :: Percent
  -- ^ Premium per $100 of TIV this year, four decimal places.
  , analysisFlatRatePremium :: Money
  , analysisPureRateChange :: Percent
  -- ^ Exposure-adjusted: renewal against flat-rate premium.
  , analysisGrossPremiumChange :: Percent
  -- ^ Year on year: renewal against expiring premium, TIV change included.
  , analysisExposureDelta :: Money
  -- ^ Dollars of change caused by TIV moving (flat-rate less expiring).
  , analysisRateDelta :: Money
  -- ^ Dollars of change caused by rate moving (renewal less flat-rate).
  }
  deriving (Eq, Show)

-- | Compare this year with last. The two must be in the same currency
-- (nothing is converted).
analyseRenewal :: ExpiringTerms -> RenewalTerms -> Either RenewalError RenewalAnalysis
analyseRenewal expiring renewal = do
  if expiringTermsCurrency expiring /= renewalTermsCurrency renewal
    then Left (RenewalCurrencyMismatch (expiringTermsCurrency expiring) (renewalTermsCurrency renewal))
    else Right ()
  let flat = flatRateOf expiring (renewalTermsTiv renewal)
      expiringPrem = expiringTermsPremium expiring
      renewalPrem = renewalTermsPremium renewal
  if flat <= zeroMoney then Left FlatRatePremiumIsNil else Right ()
  Right
    RenewalAnalysis
      { analysisExpiringPremium = expiringPrem
      , analysisRenewalPremium = renewalPrem
      , analysisExpiringRate = ratePer100 expiringPrem (expiringTermsTiv expiring)
      , analysisRenewalRate = ratePer100 renewalPrem (renewalTermsTiv renewal)
      , analysisFlatRatePremium = flat
      , analysisPureRateChange = percentChange renewalPrem flat
      , analysisGrossPremiumChange = percentChange renewalPrem expiringPrem
      , analysisExposureDelta = subtractMoney flat expiringPrem
      , analysisRateDelta = subtractMoney renewalPrem flat
      }

-- | Premium per $100 of TIV, to four decimal places. The caller has already
-- checked that the TIV is above nil.
ratePer100 :: Money -> Money -> Percent
ratePer100 premium tiv =
  roundPercentToFourPlaces (rationalOf premium / rationalOf tiv * 100)

-- | @percentChange new old@ is (new - old) / old as a percentage, to four
-- places. The caller has already checked that @old@ is above nil.
percentChange :: Money -> Money -> Percent
percentChange new old =
  roundPercentToFourPlaces ((rationalOf new - rationalOf old) / rationalOf old * 100)

rationalOf :: Money -> Rational
rationalOf (Money amount) = toRational (amount :: Scientific)

-- | The bridge adds up to the cent: expiring premium plus the exposure
-- change plus the rate change is the renewal premium.
renewalReconciles :: RenewalAnalysis -> Bool
renewalReconciles analysis =
  sumMoney
    [ analysisExpiringPremium analysis
    , analysisExposureDelta analysis
    , analysisRateDelta analysis
    ]
    == analysisRenewalPremium analysis
