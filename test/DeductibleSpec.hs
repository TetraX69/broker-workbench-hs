{-# LANGUAGE OverloadedStrings #-}

-- | Tests for flat and percentage deductibles. Every figure is worked by hand.
--
-- The schedule used throughout:
--
-- > Location 1: Building 10,000,000  BPP 4,000,000  BI/EE 6,000,000  (TIV 20,000,000)
-- > Location 2: Building  5,000,000  BPP 2,000,000  BI/EE 3,000,000  (TIV 10,000,000)
-- > Location 3: Building  8,000,000  BPP 1,000,000  BI/EE 1,000,000  (TIV 10,000,000)  never damaged
module DeductibleSpec (spec) where

import Data.Text (Text)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Deductible
import Workbench.Money
import Workbench.Peril

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

exposure :: Text -> Integer -> Integer -> Integer -> LocationExposure
exposure name building bpp timeElement =
  unwrap (mkLocationExposure name (usd building) (usd bpp) (usd timeElement))

lossAt :: Text -> Integer -> Integer -> Integer -> LocationLoss
lossAt name building bpp timeElement =
  unwrap (mkLocationLoss name (usd building) (usd bpp) (usd timeElement))

schedule :: [LocationExposure]
schedule =
  [ exposure "Location 1" 10000000 4000000 6000000
  , exposure "Location 2" 5000000 2000000 3000000
  , exposure "Location 3" 8000000 1000000 1000000
  ]

-- | Location 1: Building 1,000,000 and BPP 200,000. Location 2: Building 300,000 and BI/EE 100,000.
claim :: [LocationLoss]
claim =
  [ lossAt "Location 1" 1000000 200000 0
  , lossAt "Location 2" 300000 0 100000
  ]

-- | Total loss of the claim above: 1,600,000.
claimTotal :: Money
claimTotal = usd 1600000

percentRule :: Percent -> PercentBase -> Maybe Integer -> Maybe Integer -> CapScope -> DeductibleRule
percentRule percent base floorAmount ceilingAmount scope =
  unwrap (mkPercentageRule PerilNamedWindstorm percent base (fmap usd floorAmount) (fmap usd ceilingAmount) scope)

outcomeOf :: DeductibleRule -> [LocationLoss] -> DeductibleOutcome
outcomeOf rule losses = unwrap (calculateDeductible rule schedule losses)

-- | (location, unit, percentage amount, after caps, applied) for each line.
summary :: DeductibleOutcome -> [(Text, DeductibleUnit, Money, Money, Maybe Money)]
summary outcome =
  [ (deductibleLineLocation l, deductibleLineUnit l, deductibleLinePercentAmount l, deductibleLineAfterCaps l, deductibleLineApplied l)
  | l <- outcomeLines outcome
  ]

spec :: Spec
spec = do
  describe "TIV at a location" $ do
    it "is Building + BPP + BI/EE, always worked out from the parts" $ do
      exposureTiv (exposure "Location 1" 10000000 4000000 6000000) `shouldBe` usd 20000000
      exposureTiv (exposure "Location 3" 8000000 1000000 1000000) `shouldBe` usd 10000000

  describe "a flat deductible" $ do
    let flat = unwrap (mkFlatRule PerilAllOtherPerils (usd 50000))

    it "is taken once per occurrence, however many locations are hit" $ do
      let outcome = outcomeOf flat claim
      outcomeDeductibleCalculated outcome `shouldBe` usd 50000
      outcomeDeductibleApplied outcome `shouldBe` usd 50000
      outcomePayableAfterDeductible outcome `shouldBe` usd 1550000
      outcomeLines outcome `shouldBe` []

    it "never takes more than the loss" $ do
      let outcome = outcomeOf flat [lossAt "Location 2" 30000 0 0]
      outcomeDeductibleCalculated outcome `shouldBe` usd 50000
      outcomeDeductibleApplied outcome `shouldBe` usd 30000
      outcomePayableAfterDeductible outcome `shouldBe` usd 0

    it "takes nothing when there is no loss" $ do
      outcomeDeductibleApplied (outcomeOf flat []) `shouldBe` usd 0

    it "may be nil, but not negative" $ do
      deductibleForm (unwrap (mkFlatRule PerilFlood (usd 0))) `shouldBe` FlatForm (usd 0)
      mkFlatRule PerilFlood (usd (-1)) `shouldBe` Left (FlatDeductibleCannotBeNegative (usd (-1)))

  describe "a percentage on each unit's own value, caps per unit" $ do
    let rule = percentRule (Percent 5) BaseIndividualUnitValue (Just 100000) (Just 500000) CapPerUnitLocation
        outcome = outcomeOf rule claim

    it "works out each affected unit at each affected location separately" $ do
      summary outcome
        `shouldBe` [ ("Location 1", DeductibleOnBuilding, usd 500000, usd 500000, Just (usd 500000))
                   , ("Location 1", DeductibleOnBpp, usd 200000, usd 200000, Just (usd 200000))
                   , ("Location 2", DeductibleOnBuilding, usd 250000, usd 250000, Just (usd 250000))
                   , ("Location 2", DeductibleOnTimeElement, usd 150000, usd 150000, Just (usd 100000))
                   ]

    it "adds up the calculated and the applied deductible" $ do
      outcomeTotalLoss outcome `shouldBe` claimTotal
      outcomeDeductibleCalculated outcome `shouldBe` usd 1100000
      outcomeDeductibleApplied outcome `shouldBe` usd 1050000
      outcomePayableAfterDeductible outcome `shouldBe` usd 550000

    it "does not charge a unit with no loss, or a location that was not damaged" $ do
      map deductibleLineLocation (outcomeLines outcome) `shouldBe` ["Location 1", "Location 1", "Location 2", "Location 2"]
      DeductibleOnTimeElement `notElem` [deductibleLineUnit l | l <- outcomeLines outcome, deductibleLineLocation l == "Location 1"] `shouldBe` True

    it "limits each unit's deductible to that unit's loss" $ do
      -- Location 2 BI/EE: 5% of 3,000,000 is 150,000 but only 100,000 was lost.
      [deductibleLineApplied l | l <- outcomeLines outcome, deductibleLineUnit l == DeductibleOnTimeElement]
        `shouldBe` [Just (usd 100000)]

    it "raises a unit up to the minimum" $ do
      let floored = outcomeOf (percentRule (Percent 5) BaseIndividualUnitValue (Just 300000) (Just 500000) CapPerUnitLocation) claim
      map deductibleLineAfterCaps (outcomeLines floored) `shouldBe` [usd 500000, usd 300000, usd 300000, usd 300000]
      outcomeDeductibleCalculated floored `shouldBe` usd 1400000
      outcomeDeductibleApplied floored `shouldBe` usd 1100000
      outcomePayableAfterDeductible floored `shouldBe` usd 500000

    it "brings a unit down to the maximum" $ do
      let ceiled = outcomeOf (percentRule (Percent 5) BaseIndividualUnitValue Nothing (Just 150000) CapPerUnitLocation) claim
      map deductibleLineAfterCaps (outcomeLines ceiled) `shouldBe` [usd 150000, usd 150000, usd 150000, usd 150000]
      outcomeDeductibleApplied ceiled `shouldBe` usd 550000

    it "works with no minimum or maximum at all" $ do
      let plain = outcomeOf (percentRule (Percent 5) BaseIndividualUnitValue Nothing Nothing CapPerUnitLocation) claim
      outcomeDeductibleCalculated plain `shouldBe` usd 1100000

  describe "a percentage on combined location TIV" $ do
    let rule = percentRule (Percent 5) BaseCombinedLocationTiv Nothing Nothing CapPerUnitLocation
        outcome = outcomeOf rule claim

    it "takes one deductible per damaged location, on that location's TIV" $ do
      summary outcome
        `shouldBe` [ ("Location 1", DeductibleOnWholeLocation, usd 1000000, usd 1000000, Just (usd 1000000))
                   , ("Location 2", DeductibleOnWholeLocation, usd 500000, usd 500000, Just (usd 400000))
                   ]
      map deductibleLineBase (outcomeLines outcome) `shouldBe` [usd 20000000, usd 10000000]
      map deductibleLineLoss (outcomeLines outcome) `shouldBe` [usd 1200000, usd 400000]

    it "totals the claim" $ do
      outcomeDeductibleCalculated outcome `shouldBe` usd 1500000
      outcomeDeductibleApplied outcome `shouldBe` usd 1400000
      outcomePayableAfterDeductible outcome `shouldBe` usd 200000

    it "charges only the damaged location when only one is damaged" $ do
      let single = outcomeOf rule [lossAt "Location 1" 100000 0 0]
      map deductibleLineLocation (outcomeLines single) `shouldBe` ["Location 1"]
      outcomeDeductibleApplied single `shouldBe` usd 100000

  describe "minimum and maximum applied per occurrence" $ do
    it "adds up the percentage amounts, then limits the total once" $ do
      let rule = percentRule (Percent 5) BaseIndividualUnitValue (Just 100000) (Just 500000) CapPerOccurrence
          outcome = outcomeOf rule claim
      map deductibleLinePercentAmount (outcomeLines outcome) `shouldBe` [usd 500000, usd 200000, usd 250000, usd 150000]
      outcomeDeductibleCalculated outcome `shouldBe` usd 500000
      outcomeDeductibleApplied outcome `shouldBe` usd 500000
      outcomePayableAfterDeductible outcome `shouldBe` usd 1100000

    it "shows no per-line applied amount, because the deductible is taken once off the claim" $ do
      let rule = percentRule (Percent 5) BaseIndividualUnitValue Nothing (Just 500000) CapPerOccurrence
      map deductibleLineApplied (outcomeLines (outcomeOf rule claim)) `shouldBe` replicate 4 Nothing

    it "raises the total to the minimum, but never above the loss" $ do
      -- 5% of Location 2 BPP 2,000,000 is 100,000. The minimum is 150,000. Only 10,000 was lost.
      let rule = percentRule (Percent 5) BaseIndividualUnitValue (Just 150000) Nothing CapPerOccurrence
          outcome = outcomeOf rule [lossAt "Location 2" 0 10000 0]
      outcomeDeductibleCalculated outcome `shouldBe` usd 150000
      outcomeDeductibleApplied outcome `shouldBe` usd 10000
      outcomePayableAfterDeductible outcome `shouldBe` usd 0

    it "applies to the combined-TIV base as well" $ do
      -- 2% of 20,000,000 is 400,000 and 2% of 10,000,000 is 200,000. Together 600,000, limited to 250,000.
      let rule = percentRule (Percent 2) BaseCombinedLocationTiv Nothing (Just 250000) CapPerOccurrence
          outcome = outcomeOf rule claim
      outcomeDeductibleCalculated outcome `shouldBe` usd 250000
      outcomePayableAfterDeductible outcome `shouldBe` usd 1350000

    it "does not apply a minimum when there is no loss at all" $ do
      let rule = percentRule (Percent 5) BaseIndividualUnitValue (Just 150000) Nothing CapPerOccurrence
      outcomeDeductibleCalculated (outcomeOf rule []) `shouldBe` usd 0

  describe "the minimum and maximum formula" $ do
    it "is max minimum (min maximum raw)" $ do
      applyCaps (Just (usd 100)) (Just (usd 500)) (usd 50) `shouldBe` usd 100
      applyCaps (Just (usd 100)) (Just (usd 500)) (usd 300) `shouldBe` usd 300
      applyCaps (Just (usd 100)) (Just (usd 500)) (usd 700) `shouldBe` usd 500
      applyCaps (Just (usd 100)) Nothing (usd 50) `shouldBe` usd 100
      applyCaps Nothing (Just (usd 500)) (usd 700) `shouldBe` usd 500
      applyCaps Nothing Nothing (usd 700) `shouldBe` usd 700

  describe "rounding" $ do
    it "rounds a percentage amount to the cent, exact halves away from zero" $ do
      -- 0.5% of 1.00 is exactly half a cent.
      let tiny = [unwrap (mkLocationExposure "Small" (usd 1) zeroMoney zeroMoney)]
          rule = percentRule (Percent 0.5) BaseIndividualUnitValue Nothing Nothing CapPerUnitLocation
          outcome = unwrap (calculateDeductible rule tiny [unwrap (mkLocationLoss "Small" (usd 1) zeroMoney zeroMoney)])
      map deductibleLinePercentAmount (outcomeLines outcome) `shouldBe` [Money 0.01]

    it "rounds on the full base, not on a rounded base" $ do
      -- 5% of 333,333.33 is 16,666.6665, which rounds to 16,666.67.
      let odd' = [unwrap (mkLocationExposure "Odd" (Money 333333.33) zeroMoney zeroMoney)]
          rule = percentRule (Percent 5) BaseIndividualUnitValue Nothing Nothing CapPerUnitLocation
          outcome = unwrap (calculateDeductible rule odd' [unwrap (mkLocationLoss "Odd" (usd 100000) zeroMoney zeroMoney)])
      map deductibleLinePercentAmount (outcomeLines outcome) `shouldBe` [Money 16666.67]

  describe "one rule per peril" $ do
    let wind = percentRule (Percent 5) BaseIndividualUnitValue Nothing Nothing CapPerUnitLocation
        flood = unwrap (mkFlatRule PerilFlood (usd 100000))

    it "finds the rule for a peril" $ do
      ruleForPeril PerilFlood [wind, flood] `shouldBe` Just flood
      ruleForPeril PerilEarthquake [wind, flood] `shouldBe` Nothing
      deductiblePeril wind `shouldBe` PerilNamedWindstorm

    it "refuses two rules for the same peril" $ do
      checkOneRulePerPeril [wind, flood] `shouldBe` Right [wind, flood]
      checkOneRulePerPeril [wind, flood, wind] `shouldBe` Left (DuplicateRuleForPeril PerilNamedWindstorm)

  describe "refusing bad rules" $ do
    it "needs a percentage above nil and no more than 100" $ do
      mkPercentageRule PerilFlood (Percent 0) BaseCombinedLocationTiv Nothing Nothing CapPerUnitLocation
        `shouldBe` Left (PercentageMustBeAboveNilUpTo100 (Percent 0))
      mkPercentageRule PerilFlood (Percent 100.01) BaseCombinedLocationTiv Nothing Nothing CapPerUnitLocation
        `shouldBe` Left (PercentageMustBeAboveNilUpTo100 (Percent 100.01))
      mkPercentageRule PerilFlood (Percent 100) BaseCombinedLocationTiv Nothing Nothing CapPerUnitLocation `shouldSatisfy` isRight'

    it "does not allow a negative minimum or maximum, or a minimum above the maximum" $ do
      mkPercentageRule PerilFlood (Percent 5) BaseCombinedLocationTiv (Just (usd (-1))) Nothing CapPerUnitLocation
        `shouldBe` Left (MinimumCannotBeNegative (usd (-1)))
      mkPercentageRule PerilFlood (Percent 5) BaseCombinedLocationTiv Nothing (Just (usd (-1))) CapPerUnitLocation
        `shouldBe` Left (MaximumCannotBeNegative (usd (-1)))
      mkPercentageRule PerilFlood (Percent 5) BaseCombinedLocationTiv (Just (usd 600)) (Just (usd 500)) CapPerUnitLocation
        `shouldBe` Left (MinimumAboveMaximum (usd 600) (usd 500))
      mkPercentageRule PerilFlood (Percent 5) BaseCombinedLocationTiv (Just (usd 500)) (Just (usd 500)) CapPerUnitLocation `shouldSatisfy` isRight'

    it "exposes the terms of a percentage rule" $ do
      case deductibleForm (percentRule (Percent 5) BaseCombinedLocationTiv (Just 1) (Just 2) CapPerOccurrence) of
        PercentageForm terms -> do
          percentageTermsPercent terms `shouldBe` Percent 5
          percentageTermsBase terms `shouldBe` BaseCombinedLocationTiv
          percentageTermsMinimum terms `shouldBe` Just (usd 1)
          percentageTermsMaximum terms `shouldBe` Just (usd 2)
          percentageTermsCapScope terms `shouldBe` CapPerOccurrence
        FlatForm _ -> expectationFailure "expected a percentage rule"

  describe "refusing bad values and losses" $ do
    it "needs a name, and no negative values or losses" $ do
      mkLocationExposure " " (usd 1) (usd 1) (usd 1) `shouldBe` Left LocationNameMissing
      mkLocationExposure "A" (usd (-1)) (usd 1) (usd 1) `shouldBe` Left (ValueCannotBeNegative "A" (usd (-1)))
      mkLocationLoss " " (usd 1) (usd 1) (usd 1) `shouldBe` Left LocationNameMissing
      mkLocationLoss "A" (usd 1) (usd (-5)) (usd 1) `shouldBe` Left (LossAmountCannotBeNegative "A" (usd (-5)))

    it "refuses a loss at a location that is not on the schedule, even a nil one" $ do
      let rule = percentRule (Percent 5) BaseIndividualUnitValue Nothing Nothing CapPerUnitLocation
      calculateDeductible rule schedule [lossAt "Location 9" 1000 0 0] `shouldBe` Left (LossAtUnknownLocation "Location 9")
      calculateDeductible rule schedule [lossAt "Location 9" 0 0 0] `shouldBe` Left (LossAtUnknownLocation "Location 9")

    it "refuses a location listed twice" $ do
      let rule = percentRule (Percent 5) BaseIndividualUnitValue Nothing Nothing CapPerUnitLocation
      calculateDeductible rule (schedule ++ take 1 schedule) claim `shouldBe` Left (DuplicateExposureLocation "Location 1")
      calculateDeductible rule schedule (claim ++ take 1 claim) `shouldBe` Left (DuplicateLossLocation "Location 1")

    it "reads the parts of a loss" $ do
      let loss = lossAt "Location 1" 1000000 200000 50000
      (lossLocation loss, lossBuilding loss, lossBpp loss, lossTimeElement loss) `shouldBe` ("Location 1", usd 1000000, usd 200000, usd 50000)
      lossTotal loss `shouldBe` usd 1250000

  describe "labels" $ do
    it "names the units" $ do
      map deductibleUnitLabel [DeductibleOnBuilding, DeductibleOnBpp, DeductibleOnTimeElement, DeductibleOnWholeLocation]
        `shouldBe` ["Building", "BPP", "Time Element (BI/EE)", "Whole location"]

isRight' :: Either a b -> Bool
isRight' result = case result of
  Right _ -> True
  Left _ -> False
