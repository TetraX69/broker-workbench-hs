{-# LANGUAGE OverloadedStrings #-}

-- | Tests for renewal rate change. Figures are worked by hand; the first
-- example uses the prototype's own renewal pair (#638 expiring, #648 renewal,
-- Appendix B of the build document).
module RenewalSpec (spec) where

import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Currency
import Workbench.Money
import Workbench.Pricing.Renewal

money :: Integer -> Money
money whole = Money (fromInteger whole)

expiringOf :: Integer -> Integer -> ExpiringTerms
expiringOf tiv premium = unwrap (mkExpiringTerms USD (money tiv) (money premium))

renewalOf :: Integer -> Integer -> RenewalTerms
renewalOf tiv premium = unwrap (mkRenewalTerms USD (money tiv) (money premium))

analyse :: Integer -> Integer -> Integer -> Integer -> RenewalAnalysis
analyse expTiv expPrem renTiv renPrem =
  unwrap (analyseRenewal (expiringOf expTiv expPrem) (renewalOf renTiv renPrem))

spec :: Spec
spec = do
  describe "prototype pair #638 to #648" $ do
    let result = analyse 140860000 560000 165262000 624000
    it "works out both rates per $100 to four places" $ do
      analysisExpiringRate result `shouldBe` Percent 0.3976
      analysisRenewalRate result `shouldBe` Percent 0.3776
    it "scales last year's premium to this year's TIV" $ do
      analysisFlatRatePremium result `shouldBe` Money 657012.07
    it "separates the exposure change from the rate change" $ do
      analysisExposureDelta result `shouldBe` Money 97012.07
      analysisRateDelta result `shouldBe` Money (-33012.07)
      analysisPureRateChange result `shouldBe` Percent (-5.0246)
      analysisGrossPremiumChange result `shouldBe` Percent 11.4286
    it "adds back up to the renewal premium" $ do
      renewalReconciles result `shouldBe` True

  describe "TIV up, rate down" $ do
    let result = analyse 100000000 1000000 125000000 1062500
    it "shows a 15% rate cut inside a 6.25% bigger invoice" $ do
      analysisFlatRatePremium result `shouldBe` Money 1250000
      analysisPureRateChange result `shouldBe` Percent (-15)
      analysisGrossPremiumChange result `shouldBe` Percent 6.25
      analysisExposureDelta result `shouldBe` Money 250000
      analysisRateDelta result `shouldBe` Money (-187500)
      renewalReconciles result `shouldBe` True

  describe "TIV flat, rate up" $ do
    let result = analyse 100000000 1000000 100000000 1100000
    it "gives pure rate change equal to the year-on-year change" $ do
      analysisPureRateChange result `shouldBe` Percent 10
      analysisGrossPremiumChange result `shouldBe` Percent 10
      analysisExposureDelta result `shouldBe` Money 0
      analysisRateDelta result `shouldBe` Money 100000
      analysisRenewalRate result `shouldBe` Percent 1.1

  describe "TIV down, flat rate" $ do
    let result = analyse 100000000 1000000 80000000 800000
    it "shows a smaller invoice but no rate movement" $ do
      analysisPureRateChange result `shouldBe` Percent 0
      analysisGrossPremiumChange result `shouldBe` Percent (-20)
      analysisExposureDelta result `shouldBe` Money (-200000)
      analysisRateDelta result `shouldBe` Money 0
      renewalReconciles result `shouldBe` True

  describe "flat-rate and target premium" $ do
    it "scales by TIV only" $ do
      flatRatePremium (expiringOf 100000000 1000000) (money 125000000) `shouldBe` Right (Money 1250000)
    it "rounds half a cent away from zero" $ do
      -- 1 * 1,005 / 200 = 5.025 -> 5.03
      flatRatePremium (expiringOf 200 1) (money 1005) `shouldBe` Right (Money 5.03)
    it "applies a negative target to the flat-rate premium" $ do
      targetRenewalPremium (expiringOf 100000000 1000000) (money 125000000) (Percent (-15))
        `shouldBe` Right (Money 1062500)
    it "applies a positive target" $ do
      targetRenewalPremium (expiringOf 100000000 1000000) (money 100000000) (Percent 7.5)
        `shouldBe` Right (Money 1075000)
    it "rounds the target premium to the cent" $ do
      -- 333.33 * 0.85 = 283.3305 -> 283.33
      let expiring = unwrap (mkExpiringTerms USD (money 100) (Money 333.33))
      targetRenewalPremium expiring (money 100) (Percent (-15)) `shouldBe` Right (Money 283.33)
    it "refuses a target below minus 100%" $ do
      targetRenewalPremium (expiringOf 100 100) (money 100) (Percent (-100.01))
        `shouldBe` Left (TargetChangeBelowMinus100 (Percent (-100.01)))
    it "allows exactly minus 100%" $ do
      targetRenewalPremium (expiringOf 100 100) (money 100) (Percent (-100))
        `shouldBe` Right (Money 0)
    it "refuses a nil renewal TIV" $ do
      flatRatePremium (expiringOf 100 100) (money 0) `shouldBe` Left (RenewalTivNotPositive (money 0))

  describe "rounding" $ do
    it "uses the premiums, not the rounded rates, for the rate change" $ do
      -- Exact rate change is (1,100 - 1,000) / 1,000 = 10%; the rounded rates
      -- (0.0003 against 0.0004) would suggest a 33% move.
      let result = analyse 300000000 1000 300000000 1100
      analysisExpiringRate result `shouldBe` Percent 0.0003
      analysisRenewalRate result `shouldBe` Percent 0.0004
      analysisPureRateChange result `shouldBe` Percent 10
    it "keeps the reconciliation exact when the flat-rate premium is rounded" $ do
      let result = analyse 3 100 7 250
      renewalReconciles result `shouldBe` True

  describe "refusals" $ do
    it "refuses nil or negative expiring TIV" $ do
      mkExpiringTerms USD (money 0) (money 1) `shouldBe` Left (ExpiringTivNotPositive (money 0))
      mkExpiringTerms USD (money (-5)) (money 1) `shouldBe` Left (ExpiringTivNotPositive (money (-5)))
    it "refuses nil or negative expiring premium" $ do
      mkExpiringTerms USD (money 1) (money 0) `shouldBe` Left (ExpiringPremiumNotPositive (money 0))
      mkExpiringTerms USD (money 1) (money (-1)) `shouldBe` Left (ExpiringPremiumNotPositive (money (-1)))
    it "refuses nil or negative renewal TIV" $ do
      mkRenewalTerms USD (money 0) (money 1) `shouldBe` Left (RenewalTivNotPositive (money 0))
      mkRenewalTerms USD (money (-5)) (money 1) `shouldBe` Left (RenewalTivNotPositive (money (-5)))
    it "refuses a negative renewal premium but accepts nil" $ do
      mkRenewalTerms USD (money 1) (money (-1)) `shouldBe` Left (RenewalPremiumNegative (money (-1)))
      mkRenewalTerms USD (money 1) (money 0) `shouldSatisfy` isRight'
    it "refuses two different currencies without converting" $ do
      let renewal = unwrap (mkRenewalTerms CAD (money 100) (money 100))
      analyseRenewal (expiringOf 100 100) renewal `shouldBe` Left (RenewalCurrencyMismatch USD CAD)
    it "refuses when the flat-rate premium rounds to nothing" $ do
      -- 0.01 * 1 / 1,000,000 is far below half a cent.
      let expiring = unwrap (mkExpiringTerms USD (money 1000000) (Money 0.01))
      analyseRenewal expiring (renewalOf 1 1) `shouldBe` Left FlatRatePremiumIsNil
    it "shows a nil renewal premium as a 100% cut" $ do
      let result = analyse 100 100 100 0
      analysisPureRateChange result `shouldBe` Percent (-100)
      renewalReconciles result `shouldBe` True

  describe "reading the terms back" $ do
    it "returns what was put in" $ do
      let expiring = expiringOf 100 50
          renewal = renewalOf 120 60
      expiringCurrency expiring `shouldBe` USD
      expiringTiv expiring `shouldBe` money 100
      expiringPremium expiring `shouldBe` money 50
      renewalCurrency renewal `shouldBe` USD
      renewalTiv renewal `shouldBe` money 120
      renewalPremium renewal `shouldBe` money 60

isRight' :: Either a b -> Bool
isRight' result =
  case result of
    Right _ -> True
    Left _ -> False
