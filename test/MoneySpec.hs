{-# LANGUAGE OverloadedStrings #-}

-- | Tests for money and percentages: exact arithmetic, one rounding rule,
-- and reading the numbers the way brokers type them.
module MoneySpec (spec) where

import Test.Hspec
import Workbench.Money

spec :: Spec
spec = do
  describe "exact arithmetic (no floating point)" $ do
    it "adds 0.10 and 0.20 to exactly 0.30" $ do
      addMoney (Money 0.1) (Money 0.2) `shouldBe` Money 0.3

    it "sums a list of amounts" $ do
      sumMoney [Money 1000000, Money 250000.5, Money 0.25] `shouldBe` Money 1250000.75

    it "sums an empty list to zero" $ do
      sumMoney [] `shouldBe` zeroMoney

    it "subtracts" $ do
      subtractMoney (Money 100) (Money 30.5) `shouldBe` Money 69.5

    it "takes an exact percentage: 25% of 1,000,000 is 250,000" $ do
      moneyTimesPercent (Money 1000000) (Percent 25) `shouldBe` Money 250000

    it "does not round inside moneyTimesPercent" $ do
      moneyTimesPercent (Money 1000) (Percent 33.3333) `shouldBe` Money 333.333

  describe "roundToCents (half away from zero)" $ do
    it "rounds 1.005 up to 1.01" $ do
      roundToCents (Money 1.005) `shouldBe` Money 1.01

    it "rounds -1.005 to -1.01, so additional and return premiums mirror each other" $ do
      roundToCents (Money (-1.005)) `shouldBe` Money (-1.01)

    it "rounds 1.004 down to 1.00" $ do
      roundToCents (Money 1.004) `shouldBe` Money 1

    it "leaves an amount already in cents alone" $ do
      roundToCents (Money 12.34) `shouldBe` Money 12.34

  describe "isWithinTolerance" $ do
    it "accepts a difference equal to the tolerance" $ do
      isWithinTolerance (Money 0.01) (Money 100.00) (Money 100.01) `shouldBe` True

    it "rejects a difference larger than the tolerance" $ do
      isWithinTolerance (Money 0.01) (Money 100.00) (Money 100.02) `shouldBe` False

  describe "mkPercent" $ do
    it "accepts 0 and 100" $ do
      mkPercent 0 `shouldBe` Right (Percent 0)
      mkPercent 100 `shouldBe` Right (Percent 100)

    it "refuses a share above 100" $ do
      mkPercent 100.01 `shouldBe` Left (PercentOutOfRange 100.01)

    it "refuses a negative share" $ do
      mkPercent (-1) `shouldBe` Left (PercentOutOfRange (-1))

  describe "parseDecimal" $ do
    it "reads whole numbers, decimals and signs" $ do
      parseDecimal "12" `shouldBe` Just 12
      parseDecimal "-3.50" `shouldBe` Just (-3.5)
      parseDecimal "+0.075" `shouldBe` Just 0.075

    it "refuses commas, symbols, exponents and empty text" $ do
      parseDecimal "1,000" `shouldBe` Nothing
      parseDecimal "$5" `shouldBe` Nothing
      parseDecimal "1e6" `shouldBe` Nothing
      parseDecimal "" `shouldBe` Nothing
      parseDecimal "." `shouldBe` Nothing

  describe "parseLooseDecimal" $ do
    it "strips dollar signs and thousands commas" $ do
      parseLooseDecimal "$1,234,567.50" `shouldBe` Just 1234567.5

    it "reads pound and euro amounts" $ do
      parseLooseDecimal "\163\&250,000" `shouldBe` Just 250000
      parseLooseDecimal "\8364 99.5" `shouldBe` Just 99.5
      parseLooseDecimal "\8364\&995" `shouldBe` Just 995

    it "reads a percent sign" $ do
      parseLooseDecimal "17.5%" `shouldBe` Just 17.5

    it "reads accounting negatives such as (1,000)" $ do
      parseLooseDecimal "(1,000)" `shouldBe` Just (-1000)

    it "refuses words" $ do
      parseLooseDecimal "TBC" `shouldBe` Nothing

  describe "parseMoneyShorthand" $ do
    it "reads m, mm, mn, k and bn" $ do
      parseMoneyShorthand "25m" `shouldBe` Right (Money 25000000)
      parseMoneyShorthand "25MM" `shouldBe` Right (Money 25000000)
      parseMoneyShorthand "2.5mn" `shouldBe` Right (Money 2500000)
      parseMoneyShorthand "750k" `shouldBe` Right (Money 750000)
      parseMoneyShorthand "1.5bn" `shouldBe` Right (Money 1500000000)

    it "reads a plain number with commas" $ do
      parseMoneyShorthand "25,000,000" `shouldBe` Right (Money 25000000)

    it "refuses an empty entry instead of reading it as zero" $ do
      parseMoneyShorthand "" `shouldBe` Left (NotANumber "")

    it "refuses a suffix with no number" $ do
      parseMoneyShorthand "m" `shouldBe` Left (NotANumber "m")

  describe "showing numbers" $ do
    it "renders money with two decimals" $ do
      renderMoney (Money 1234567.5) `shouldBe` "1234567.50"
      renderMoney (Money 0) `shouldBe` "0.00"

    it "renders a whole percentage without decimals" $ do
      renderPercent (Percent 25) `shouldBe` "25%"

    it "renders a fractional percentage" $ do
      renderPercent (Percent 17.5) `shouldBe` "17.5%"
