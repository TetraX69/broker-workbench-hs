{-# LANGUAGE OverloadedStrings #-}

-- | Tests for perils and sublimits. Every figure is worked by hand.
--
-- The cover used throughout: programme limit 50,000,000, with
--
-- > Flood        annual aggregate  5,000,000
-- > Named Wind   per occurrence   20,000,000
-- > Earthquake   per occurrence   10,000,000 and annual aggregate 15,000,000
module PerilSpec (spec) where

import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Deductible
import Workbench.Money
import Workbench.Peril

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

sublimit :: Peril -> SublimitBasis -> Integer -> Sublimit
sublimit peril basis amount = unwrap (mkSublimit peril basis (usd amount))

cover :: PerilCover
cover =
  unwrap
    ( mkPerilCover
        (usd 50000000)
        [ sublimit PerilFlood SublimitAnnualAggregate 5000000
        , sublimit PerilNamedWindstorm SublimitPerOccurrence 20000000
        , sublimit PerilEarthquake SublimitPerOccurrence 10000000
        , sublimit PerilEarthquake SublimitAnnualAggregate 15000000
        ]
    )

-- | One loss event: what is recovered, what held it down, and the period afterwards.
recover :: PerilCover -> Peril -> Integer -> PolicyPeriodUse -> Recovery
recover thisCover peril loss use = unwrap (recoverLoss thisCover peril (usd loss) use)

spec :: Spec
spec = do
  restoreSpec
  describe "perils" $ do
    it "covers AOP, Named Windstorm, Earthquake, Flood and Convective Storm" $ do
      length allPerils `shouldBe` 5
      map perilLabel allPerils
        `shouldBe` ["All Other Perils (AOP)", "Named Windstorm", "Earthquake", "Flood", "Convective Storm"]

    it "names the two sublimit bases" $ do
      sublimitBasisLabel SublimitPerOccurrence `shouldBe` "per occurrence"
      sublimitBasisLabel SublimitAnnualAggregate `shouldBe` "annual aggregate"

  describe "building a cover" $ do
    it "keeps the programme limit and the sublimits" $ do
      perilCoverProgrammeLimit cover `shouldBe` usd 50000000
      length (perilCoverSublimits cover) `shouldBe` 4

    it "reads a sublimit back" $ do
      let flood = sublimit PerilFlood SublimitAnnualAggregate 5000000
      (sublimitPeril flood, sublimitBasis flood, sublimitAmount flood)
        `shouldBe` (PerilFlood, SublimitAnnualAggregate, usd 5000000)

    it "refuses a sublimit of nil or less: that is an exclusion, not a sublimit" $ do
      mkSublimit PerilFlood SublimitPerOccurrence (usd 0) `shouldBe` Left (SublimitMustBePositive PerilFlood (usd 0))
      mkSublimit PerilFlood SublimitPerOccurrence (usd (-5)) `shouldBe` Left (SublimitMustBePositive PerilFlood (usd (-5)))

    it "refuses a sublimit above the programme limit: it is a cap inside the limit, never extra limit" $ do
      mkPerilCover (usd 50000000) [sublimit PerilFlood SublimitPerOccurrence 60000000]
        `shouldBe` Left (SublimitAboveProgrammeLimit PerilFlood (usd 60000000) (usd 50000000))

    it "allows a sublimit equal to the programme limit" $ do
      mkPerilCover (usd 50000000) [sublimit PerilFlood SublimitPerOccurrence 50000000] `shouldSatisfy` isRight'

    it "refuses a programme limit of nil" $ do
      mkPerilCover (usd 0) [] `shouldBe` Left (ProgrammeLimitMustBePositive (usd 0))

    it "refuses two sublimits of the same kind for one peril, but allows one of each kind" $ do
      mkPerilCover
        (usd 50000000)
        [sublimit PerilFlood SublimitPerOccurrence 1000000, sublimit PerilFlood SublimitPerOccurrence 2000000]
        `shouldBe` Left (DuplicateSublimit PerilFlood SublimitPerOccurrence)
      mkPerilCover
        (usd 50000000)
        [sublimit PerilFlood SublimitPerOccurrence 1000000, sublimit PerilFlood SublimitAnnualAggregate 2000000]
        `shouldSatisfy` isRight'

  describe "a peril with no sublimit" $ do
    it "recovers the whole loss up to the programme limit" $ do
      let result = recover cover PerilAllOtherPerils 40000000 startPolicyPeriod
      recoveryAmount result `shouldBe` usd 40000000
      recoveryLimitedBy result `shouldBe` NotLimited

    it "is held to the programme limit, which no sublimit can exceed" $ do
      let result = recover cover PerilAllOtherPerils 80000000 startPolicyPeriod
      recoveryAmount result `shouldBe` usd 50000000
      recoveryLimitedBy result `shouldBe` LimitedByProgrammeLimit

  describe "a per-occurrence sublimit" $ do
    it "caps each occurrence" $ do
      let result = recover cover PerilNamedWindstorm 30000000 startPolicyPeriod
      recoveryAmount result `shouldBe` usd 20000000
      recoveryLimitedBy result `shouldBe` LimitedByOccurrenceSublimit

    it "does not erode: the next occurrence has the full sublimit again" $ do
      let first = recover cover PerilNamedWindstorm 30000000 startPolicyPeriod
          second = recover cover PerilNamedWindstorm 30000000 (recoveryPeriodUse first)
      recoveryAmount second `shouldBe` usd 20000000
      recoveryPeriodUse first `shouldBe` startPolicyPeriod

    it "pays a loss equal to the sublimit in full, with nothing holding it down" $ do
      let result = recover cover PerilNamedWindstorm 20000000 startPolicyPeriod
      recoveryAmount result `shouldBe` usd 20000000
      recoveryLimitedBy result `shouldBe` NotLimited

  describe "an annual aggregate sublimit" $ do
    it "is eroded by each recovery" $ do
      let first = recover cover PerilFlood 3000000 startPolicyPeriod
      recoveryAmount first `shouldBe` usd 3000000
      aggregateUsed PerilFlood (recoveryPeriodUse first) `shouldBe` usd 3000000
      aggregateRemaining cover PerilFlood (recoveryPeriodUse first) `shouldBe` Just (usd 2000000)

    it "pays only what is left, then nothing" $ do
      let first = recover cover PerilFlood 3000000 startPolicyPeriod
          second = recover cover PerilFlood 4000000 (recoveryPeriodUse first)
          third = recover cover PerilFlood 1000000 (recoveryPeriodUse second)
      recoveryAmount second `shouldBe` usd 2000000
      recoveryLimitedBy second `shouldBe` LimitedByAggregateSublimit
      aggregateRemaining cover PerilFlood (recoveryPeriodUse second) `shouldBe` Just (usd 0)
      recoveryAmount third `shouldBe` usd 0
      recoveryLimitedBy third `shouldBe` LimitedByAggregateSublimit

    it "resets to full at each renewal" $ do
      let spent = recoveryPeriodUse (recover cover PerilFlood 5000000 startPolicyPeriod)
      aggregateRemaining cover PerilFlood spent `shouldBe` Just (usd 0)
      aggregateRemaining cover PerilFlood startPolicyPeriod `shouldBe` Just (usd 5000000)
      recoveryAmount (recover cover PerilFlood 4000000 startPolicyPeriod) `shouldBe` usd 4000000

    it "is kept for each peril on its own" $ do
      let afterFlood = recoveryPeriodUse (recover cover PerilFlood 5000000 startPolicyPeriod)
      aggregateRemaining cover PerilEarthquake afterFlood `shouldBe` Just (usd 15000000)
      aggregateUsed PerilEarthquake afterFlood `shouldBe` usd 0

    it "does not exist for a peril that has none" $ do
      aggregateRemaining cover PerilNamedWindstorm startPolicyPeriod `shouldBe` Nothing
      aggregateRemaining cover PerilAllOtherPerils startPolicyPeriod `shouldBe` Nothing

  describe "a peril with both kinds of sublimit" $ do
    it "is held by whichever cap is smaller at the time" $ do
      let first = recover cover PerilEarthquake 12000000 startPolicyPeriod
          second = recover cover PerilEarthquake 12000000 (recoveryPeriodUse first)
      recoveryAmount first `shouldBe` usd 10000000
      recoveryLimitedBy first `shouldBe` LimitedByOccurrenceSublimit
      -- 5,000,000 is left of the 15,000,000 aggregate, less than the 10,000,000 per occurrence.
      recoveryAmount second `shouldBe` usd 5000000
      recoveryLimitedBy second `shouldBe` LimitedByAggregateSublimit

  describe "a sublimit the same size as the programme limit" $ do
    it "is reported as the sublimit, the more specific wording" $ do
      let same = unwrap (mkPerilCover (usd 10000000) [sublimit PerilFlood SublimitPerOccurrence 10000000])
          result = recover same PerilFlood 20000000 startPolicyPeriod
      recoveryAmount result `shouldBe` usd 10000000
      recoveryLimitedBy result `shouldBe` LimitedByOccurrenceSublimit

  describe "a loss of nil" $ do
    it "recovers nothing and erodes nothing" $ do
      let result = recover cover PerilFlood 0 startPolicyPeriod
      recoveryAmount result `shouldBe` usd 0
      recoveryLimitedBy result `shouldBe` NotLimited
      aggregateUsed PerilFlood (recoveryPeriodUse result) `shouldBe` usd 0

    it "is refused when negative" $ do
      recoverLoss cover PerilFlood (usd (-1)) startPolicyPeriod `shouldBe` Left (LossCannotBeNegative (usd (-1)))

  describe "after the deductible" $ do
    it "caps the loss left after the deductible, not the gross loss" $ do
      -- Named Windstorm, 5% on each unit's value, minimum 100,000, maximum 500,000, per unit.
      let schedule =
            [ unwrap (mkLocationExposure "Location 1" (usd 10000000) (usd 4000000) (usd 6000000))
            , unwrap (mkLocationExposure "Location 2" (usd 5000000) (usd 2000000) (usd 3000000))
            ]
          losses =
            [ unwrap (mkLocationLoss "Location 1" (usd 1000000) (usd 200000) zeroMoney)
            , unwrap (mkLocationLoss "Location 2" (usd 300000) zeroMoney (usd 100000))
            ]
          rule = unwrap (mkPercentageRule PerilNamedWindstorm (Percent 5) BaseIndividualUnitValue (Just (usd 100000)) (Just (usd 500000)) CapPerUnitLocation)
          afterDeductible = outcomePayableAfterDeductible (unwrap (calculateDeductible rule schedule losses))
          smallSublimit = unwrap (mkPerilCover (usd 50000000) [sublimit PerilNamedWindstorm SublimitPerOccurrence 400000])
          result = recover smallSublimit PerilNamedWindstorm 550000 startPolicyPeriod
      -- 1,600,000 loss less 1,050,000 deductible leaves 550,000, which the 400,000 sublimit then caps.
      afterDeductible `shouldBe` usd 550000
      recoveryAmount (unwrap (recoverLoss smallSublimit PerilNamedWindstorm afterDeductible startPolicyPeriod)) `shouldBe` usd 400000
      recoveryLimitedBy result `shouldBe` LimitedByOccurrenceSublimit

-- | A client can send back what earlier claims in the period already used.
restoreSpec :: Spec
restoreSpec =
  describe "restoring a policy period's used aggregates" $ do
    it "gives back what was used, per peril and overall" $ do
      let restored = unwrap (restorePolicyPeriodUse [(PerilFlood, usd 300000), (PerilEarthquake, usd 50000)] (usd 350000))
      aggregateUsed PerilFlood restored `shouldBe` usd 300000
      aggregateUsed PerilEarthquake restored `shouldBe` usd 50000
      aggregateUsed PerilNamedWindstorm restored `shouldBe` zeroMoney
      overallAggregateUsed restored `shouldBe` usd 350000
    it "adds up a peril that is listed twice" $ do
      let restored = unwrap (restorePolicyPeriodUse [(PerilFlood, usd 100000), (PerilFlood, usd 25000)] zeroMoney)
      aggregateUsed PerilFlood restored `shouldBe` usd 125000
    it "equals a fresh period when nothing was used" $
      unwrap (restorePolicyPeriodUse [] zeroMoney) `shouldBe` startPolicyPeriod
    it "refuses a negative amount used" $ do
      restorePolicyPeriodUse [(PerilFlood, usd (-1))] zeroMoney `shouldBe` Left (LossCannotBeNegative (usd (-1)))
      restorePolicyPeriodUse [] (usd (-5)) `shouldBe` Left (LossCannotBeNegative (usd (-5)))

isRight' :: Either a b -> Bool
isRight' result = case result of
  Right _ -> True
  Left _ -> False
