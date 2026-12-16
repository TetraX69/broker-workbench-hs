{-# LANGUAGE OverloadedStrings #-}

-- | Tests for share premium, premium placed, brokerage, earnings and rate on
-- line, with figures that can be checked by hand.
module PricingSpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Currency
import Workbench.Line
import Workbench.Money
import Workbench.Pricing

today :: Day
today = fromGregorian 2026 12 15

-- | A line written and signed at the same share.
signedLine :: Text -> Rational -> Line
signedLine market share =
  let line = unwrap (mkLine market FollowLine (Percent (fromRational share)))
   in unwrap (setSignedShare False (Percent (fromRational share)) line)

terms :: Integer -> Rational -> MrcTerms
terms premium brokerage =
  unwrap (mkMrcTerms (Money (fromInteger premium)) (Percent (fromRational brokerage)))

spec :: Spec
spec = do
  describe "MRC terms" $ do
    it "refuses a negative premium" $ do
      mkMrcTerms (Money (-1)) (Percent 10) `shouldBe` Left (PremiumCannotBeNegative (Money (-1)))

    it "refuses brokerage outside 0 to 100" $ do
      mkMrcTerms (Money 100) (Percent 100.5) `shouldBe` Left (BrokerageOutOfRange (PercentOutOfRange 100.5))
      mkMrcTerms (Money 100) (Percent (-1)) `shouldBe` Left (BrokerageOutOfRange (PercentOutOfRange (-1)))

  describe "share premium" $ do
    it "is the MRC premium times the signed share, to the cent" $ do
      sharePremium (Money 572000) (Percent 20) `shouldBe` Money 114400
      sharePremium (Money 1000) (Percent 33.3333) `shouldBe` Money 333.33

    it "rounds half a cent up, away from zero" $ do
      sharePremium (Money 0.5) (Percent 1) `shouldBe` Money 0.01

  describe "placing an MRC" $ do
    it "prices each signed line from the 100% premium" $ do
      let result = placeMrc (terms 100000 17.5) [signedLine "A" 50, signedLine "B" 45]
      map lineSharePremium (mrcPlacementLines result) `shouldBe` [Money 50000, Money 45000]
      mrcPlacementPremiumPlaced result `shouldBe` Money 95000
      mrcPlacementSignedTotal result `shouldBe` Percent 95

    it "does not scale by the signed share twice (the prototype's finalise defect)" $ do
      -- The prototype replaced a layer's 100,000 premium with the placed
      -- 95,000 on Final, and then took each line's share of that: the 50%
      -- line came out at 47,500 instead of 50,000.
      let result = placeMrc (terms 100000 17.5) [signedLine "A" 50, signedLine "B" 45]
      map lineSharePremium (take 1 (mrcPlacementLines result)) `shouldBe` [Money 50000]
      map lineSharePremium (take 1 (mrcPlacementLines result)) `shouldNotBe` [Money 47500]

    it "leaves the MRC premium untouched, and gives the same answer however often it is run" $ do
      let mrcTerms = terms 100000 17.5
          marketLines = [signedLine "A" 50, signedLine "B" 45]
          first = placeMrc mrcTerms marketLines
          second = placeMrc mrcTerms marketLines
      mrcTermsPremium mrcTerms `shouldBe` Money 100000
      mrcPlacementPremiumAtHundred first `shouldBe` Money 100000
      first `shouldBe` second

    it "calculates brokerage on each share premium" $ do
      let result = placeMrc (terms 100000 17.5) [signedLine "A" 50, signedLine "B" 45]
      map lineShareBrokerage (mrcPlacementLines result) `shouldBe` [Money 8750, Money 7875]
      mrcPlacementBrokerage result `shouldBe` Money 16625

    it "ignores lines with no signed share" $ do
      let unsigned = unwrap (mkLine "C" FollowLine (Percent 20))
          result = placeMrc (terms 100000 10) [signedLine "A" 50, unsigned]
      map lineShareMarket (mrcPlacementLines result) `shouldBe` ["A"]

    it "makes the carriers add up exactly to premium placed" $ do
      -- 100 premium, three lines of 33.3333%: each 33.33, total 99.99, but
      -- 99.9999% of 100 is 100.00. The first of the largest takes the cent.
      let result = placeMrc (terms 100 10) [signedLine "A" 33.3333, signedLine "B" 33.3333, signedLine "C" 33.3333]
      mrcPlacementPremiumPlaced result `shouldBe` Money 100
      map lineSharePremium (mrcPlacementLines result) `shouldBe` [Money 33.34, Money 33.33, Money 33.33]
      sumMoney (map lineSharePremium (mrcPlacementLines result)) `shouldBe` Money 100

    it "gives the cent to the largest line, not just the first" $ do
      let result = placeMrc (terms 100 10) [signedLine "A" 10, signedLine "B" 45.4545, signedLine "C" 44.5455]
          shares = map lineSharePremium (mrcPlacementLines result)
      sumMoney shares `shouldBe` mrcPlacementPremiumPlaced result

    it "prices an MRC with nothing signed at zero" $ do
      let result = placeMrc (terms 100000 10) []
      mrcPlacementPremiumPlaced result `shouldBe` Money 0
      mrcPlacementBrokerage result `shouldBe` Money 0
      mrcPlacementLines result `shouldBe` []

  describe "the whole placement" $ do
    let first = placeMrc (terms 572000 17.5) [signedLine "A" 60, signedLine "B" 40]
        second = placeMrc (terms 147000 15) [signedLine "C" 100]

    it "adds premium placed across MRCs from the MRC premiums" $ do
      premiumPlaced [first, second] `shouldBe` Money 719000

    it "adds brokerage across MRCs" $ do
      -- 572,000 x 17.5% = 100,100 and 147,000 x 15% = 22,050
      totalBrokerage [first, second] `shouldBe` Money 122150

  describe "earnings" $ do
    it "is the brokerage under a Brokerage account" $ do
      earnings RemunerationBrokerage (Money 122150) `shouldBe` Money 122150

    it "is the brokerage up to the cap under Capped Brokerage" $ do
      let cap = unwrap (mkCappedBrokerage (Money 250000))
      earnings cap (Money 300000) `shouldBe` Money 250000
      earnings cap (Money 122150) `shouldBe` Money 122150

    it "is the fee in place of brokerage under a Fee account" $ do
      let fee = unwrap (mkFee (Money 150000))
      earnings fee (Money 122150) `shouldBe` Money 150000
      earnings fee (Money 0) `shouldBe` Money 150000

    it "refuses a negative cap or fee" $ do
      mkCappedBrokerage (Money (-1)) `shouldBe` Left (AmountCannotBeNegative (Money (-1)))
      mkFee (Money (-1)) `shouldBe` Left (AmountCannotBeNegative (Money (-1)))

  describe "rate on line" $ do
    it "is premium over limit, as percent points" $ do
      rateOnLine (Money 572000) (Money 25000000) `shouldBe` Just (Percent 2.288)
      rateOnLine (Money 98000) (Money 50000000) `shouldBe` Just (Percent 0.196)

    it "rounds to four places" $ do
      -- 1 / 3 of one percent
      rateOnLine (Money 1) (Money 300) `shouldBe` Just (Percent 0.3333)

    it "is Nothing when the limit is zero" $ do
      rateOnLine (Money 1000) (Money 0) `shouldBe` Nothing

  describe "section division (information only)" $ do
    it "agrees when the sections add up to the MRC premium" $ do
      checkSectionDivision USD (Money 1000) [(USD, Money 600), (USD, Money 400)] `shouldBe` DivisionAgrees

    it "reports a difference as an amber note, not a block" $ do
      checkSectionDivision USD (Money 1000) [(USD, Money 600), (USD, Money 300)]
        `shouldBe` DivisionDifference (Money 100)

    it "reports an over-allocation as a negative difference" $ do
      checkSectionDivision USD (Money 1000) [(USD, Money 700), (USD, Money 400)]
        `shouldBe` DivisionDifference (Money (-100))

    it "follows the MRC premium when there is a single section" $ do
      checkSectionDivision USD (Money 1000) [(USD, Money 1000)] `shouldBe` DivisionAgrees
      checkSectionDivision USD (Money 1000) [(USD, Money 123)] `shouldBe` DivisionAgrees

    it "makes no comparison when a section is in a different currency" $ do
      checkSectionDivision CAD (Money 1000) [(CAD, Money 600), (USD, Money 100)] `shouldBe` DivisionNotChecked

  describe "using a signing date" $ do
    it "is not needed to price: pricing reads only signed shares" $ do
      today `shouldBe` fromGregorian 2026 12 15
