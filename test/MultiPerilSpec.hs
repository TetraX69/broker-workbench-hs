{-# LANGUAGE OverloadedStrings #-}

-- | Tests for occurrences with more than one peril. Every figure is worked by hand.
--
-- The tower (all USD): Primary 25,000,000 xs 0 (Alpha 60%, Beta 40%),
-- Excess of Loss 25,000,000 xs 25,000,000 (Alpha 50%, Gamma 30%, Delta 20%),
-- Excess of Loss 50,000,000 xs 50,000,000 (Epsilon 70%, Zeta 30%).
--
-- The schedule: Location 1 has Building 40,000,000, BPP 20,000,000 and
-- BI/EE 20,000,000 (TIV 80,000,000); Location 2 has 10,000,000 in total.
--
-- Deductibles: Named Windstorm 5% of combined location TIV (4,000,000 at
-- Location 1); Flood a flat 500,000; AOP a flat 1,000,000.
module MultiPerilSpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.ClaimRecovery
import Workbench.Currency
import Workbench.Deductible
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Peril

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

signedLine :: Text -> Integer -> Line
signedLine market share =
  unwrap
    ( do
        line <- mkLine market FollowLine (Percent (fromInteger share))
        setSignedShare False (Percent (fromInteger share)) line
    )

towerLayerOf :: LayerType -> Integer -> Integer -> [Line] -> TowerLayer
towerLayerOf kind limit attachment lines' =
  unwrap (mkTowerLayer (unwrap (mkLayer kind (usd limit) (usd attachment))) lines')

tower :: [TowerLayer]
tower =
  [ towerLayerOf Primary 25000000 0 [signedLine "Alpha" 60, signedLine "Beta" 40]
  , towerLayerOf ExcessOfLoss 25000000 25000000 [signedLine "Alpha" 50, signedLine "Gamma" 30, signedLine "Delta" 20]
  , towerLayerOf ExcessOfLoss 50000000 50000000 [signedLine "Epsilon" 70, signedLine "Zeta" 30]
  ]

schedule :: [LocationExposure]
schedule =
  [ unwrap (mkLocationExposure "Location 1" (usd 40000000) (usd 20000000) (usd 20000000))
  , unwrap (mkLocationExposure "Location 2" (usd 5000000) (usd 3000000) (usd 2000000))
  ]

lossAt :: Text -> Integer -> Integer -> Integer -> LocationLoss
lossAt name building bpp timeElement =
  unwrap (mkLocationLoss name (usd building) (usd bpp) (usd timeElement))

windRule :: DeductibleRule
windRule = unwrap (mkPercentageRule PerilNamedWindstorm (Percent 5) BaseCombinedLocationTiv Nothing Nothing CapPerUnitLocation)

floodRule :: DeductibleRule
floodRule = unwrap (mkFlatRule PerilFlood (usd 500000))

aopRule :: DeductibleRule
aopRule = unwrap (mkFlatRule PerilAllOtherPerils (usd 1000000))

wind :: Integer -> PerilLoss
wind building = PerilLoss PerilNamedWindstorm windRule [lossAt "Location 1" building 0 0]

flood :: Integer -> PerilLoss
flood bpp = PerilLoss PerilFlood floodRule [lossAt "Location 1" 0 bpp 0]

openCover :: PerilCover
openCover = unwrap (mkPerilCover (usd 150000000) [])

occurrence :: DeductibleWording -> [PerilLoss] -> PerilCover -> PolicyPeriodUse -> OccurrenceInput
occurrence wording perilLosses cover use =
  OccurrenceInput
    { occurrenceInputAccountCurrency = USD
    , occurrenceInputDateOfLoss = day 2026 9 20
    , occurrenceInputPolicyInception = day 2026 1 1
    , occurrenceInputPolicyExpiry = day 2026 12 31
    , occurrenceInputDeductibleWording = wording
    , occurrenceInputExposures = schedule
    , occurrenceInputPerilLosses = perilLosses
    , occurrenceInputPerilCover = cover
    , occurrenceInputPeriodUse = use
    , occurrenceInputTower = tower
    }

day :: Integer -> Int -> Int -> Day
day = fromGregorian

worked :: OccurrenceInput -> ClaimResult
worked input = unwrap (recoverOccurrence input)

refusal :: OccurrenceInput -> Maybe ClaimError
refusal input =
  case recoverOccurrence input of
    Left err -> Just err
    Right _ -> Nothing

perilBorne :: Peril -> ClaimResult -> Maybe Money
perilBorne peril result =
  lookup peril [(perilOutcomePeril o, perilOutcomeDeductibleBorne o) | o <- claimResultPerilBreakdown result]

perilRecovery :: Peril -> ClaimResult -> Maybe Money
perilRecovery peril result =
  lookup peril [(perilOutcomePeril o, perilOutcomeRecovery o) | o <- claimResultPerilBreakdown result]

spec :: Spec
spec = do
  describe "wind and flood in one storm, highest deductible applies" $ do
    -- Wind 10,000,000 (deductible 4,000,000), flood 6,000,000 (deductible 500,000).
    -- Gross 16,000,000. Only the highest, 4,000,000, applies, charged against wind.
    -- Net: wind 6,000,000 + flood 6,000,000 = 12,000,000, all in layer 1.
    let result = worked (occurrence HighestDeductibleApplies [wind 10000000, flood 6000000] openCover startPolicyPeriod)

    it "applies only the single highest deductible" $ do
      claimResultGrossLoss result `shouldBe` usd 16000000
      claimResultDeductibleBorne result `shouldBe` usd 4000000
      perilBorne PerilNamedWindstorm result `shouldBe` Just (usd 4000000)
      perilBorne PerilFlood result `shouldBe` Just (usd 0)

    it "recovers the rest and runs it up the tower" $ do
      claimResultNetAfterDeductible result `shouldBe` usd 12000000
      claimResultTotalInsuredRecovery result `shouldBe` usd 12000000
      map layerRecoveryAmount (claimResultLayers result) `shouldBe` [usd 12000000, usd 0, usd 0]

    it "reconciles: 4,000,000 + 0 + 0 + 0 + 12,000,000 = 16,000,000" $ do
      claimReconciles result `shouldBe` True

    it "gives the same answer whichever order the perils are listed in" $ do
      let reversed = worked (occurrence HighestDeductibleApplies [flood 6000000, wind 10000000] openCover startPolicyPeriod)
      claimResultDeductibleBorne reversed `shouldBe` claimResultDeductibleBorne result
      claimResultTotalInsuredRecovery reversed `shouldBe` claimResultTotalInsuredRecovery result
      perilBorne PerilNamedWindstorm reversed `shouldBe` Just (usd 4000000)

  describe "the same storm with separate deductibles" $ do
    -- Wind bears 4,000,000 and flood bears 500,000: 4,500,000 in all.
    let result = worked (occurrence SeparatePerPerilDeductible [wind 10000000, flood 6000000] openCover startPolicyPeriod)

    it "makes each peril bear its own deductible" $ do
      perilBorne PerilNamedWindstorm result `shouldBe` Just (usd 4000000)
      perilBorne PerilFlood result `shouldBe` Just (usd 500000)
      claimResultDeductibleBorne result `shouldBe` usd 4500000
      claimResultTotalInsuredRecovery result `shouldBe` usd 11500000

    it "reconciles" $ do
      claimReconciles result `shouldBe` True

  describe "two flat deductibles of the same size" $ do
    -- AOP 1,000,000 and flood 1,000,000. Never stacked to 2,000,000.
    let floodOneMillion = PerilLoss PerilFlood (unwrap (mkFlatRule PerilFlood (usd 1000000))) [lossAt "Location 1" 0 5000000 0]
        aop = PerilLoss PerilAllOtherPerils aopRule [lossAt "Location 1" 5000000 0 0]

    it "takes 1,000,000 under the highest-deductible wording" $ do
      let result = worked (occurrence HighestDeductibleApplies [aop, floodOneMillion] openCover startPolicyPeriod)
      claimResultDeductibleBorne result `shouldBe` usd 1000000
      claimResultTotalInsuredRecovery result `shouldBe` usd 9000000
      claimReconciles result `shouldBe` True

    it "takes 2,000,000 when the policy separates them" $ do
      let result = worked (occurrence SeparatePerPerilDeductible [aop, floodOneMillion] openCover startPolicyPeriod)
      claimResultDeductibleBorne result `shouldBe` usd 2000000
      claimResultTotalInsuredRecovery result `shouldBe` usd 8000000

  describe "a highest deductible bigger than the loss of its own peril" $ do
    -- Wind loss only 1,000,000 against a 4,000,000 deductible; flood loss 6,000,000.
    -- Wind uses up 1,000,000 and the other 3,000,000 runs on to flood.
    let result = worked (occurrence HighestDeductibleApplies [wind 1000000, flood 6000000] openCover startPolicyPeriod)

    it "spills the rest onto the other peril" $ do
      perilBorne PerilNamedWindstorm result `shouldBe` Just (usd 1000000)
      perilBorne PerilFlood result `shouldBe` Just (usd 3000000)
      claimResultDeductibleBorne result `shouldBe` usd 4000000
      claimResultTotalInsuredRecovery result `shouldBe` usd 3000000
      claimReconciles result `shouldBe` True

  describe "a deductible bigger than the whole occurrence" $ do
    it "takes the whole loss and recovers nothing" $ do
      let result = worked (occurrence HighestDeductibleApplies [wind 1000000, flood 1000000] openCover startPolicyPeriod)
      claimResultDeductibleBorne result `shouldBe` usd 2000000
      claimResultTotalInsuredRecovery result `shouldBe` usd 0
      claimReconciles result `shouldBe` True

  describe "a peril that did no damage" $ do
    -- Flood with a nil loss must not bring its 500,000 deductible into the contest,
    -- and wind alone must give exactly what a single-peril claim gives.
    it "does not take part in the highest-deductible choice" $ do
      let quiet = PerilLoss PerilAllOtherPerils (unwrap (mkFlatRule PerilAllOtherPerils (usd 9000000))) [lossAt "Location 1" 0 0 0]
      let result = worked (occurrence HighestDeductibleApplies [wind 10000000, quiet] openCover startPolicyPeriod)
      claimResultDeductibleBorne result `shouldBe` usd 4000000

  describe "each peril against its own sublimit" $ do
    -- Flood occurrence sublimit 4,000,000. Wind 10,000,000 bears 4,000,000 (net 6,000,000).
    -- Flood 6,000,000 bears nothing but is capped at 4,000,000: 2,000,000 cut.
    let cover = unwrap (mkPerilCover (usd 150000000) [unwrap (mkSublimit PerilFlood SublimitPerOccurrence (usd 4000000))])
        result = worked (occurrence HighestDeductibleApplies [wind 10000000, flood 6000000] cover startPolicyPeriod)

    it "caps flood but not wind" $ do
      perilRecovery PerilNamedWindstorm result `shouldBe` Just (usd 6000000)
      perilRecovery PerilFlood result `shouldBe` Just (usd 4000000)
      claimResultSublimitCappedReduction result `shouldBe` usd 2000000
      claimResultLimitedBy result `shouldBe` LimitedByOccurrenceSublimit

    it "reconciles: 4,000,000 + 2,000,000 + 0 + 0 + 10,000,000 = 16,000,000" $ do
      claimResultTotalInsuredRecovery result `shouldBe` usd 10000000
      claimReconciles result `shouldBe` True

  describe "annual aggregates across two occurrences" $ do
    -- Flood annual aggregate 5,000,000, separate deductibles (flood 500,000).
    -- Occurrence 1: flood 3,000,000, net 2,500,000. Occurrence 2: flood 4,000,000, net 3,500,000,
    -- but only 2,500,000 of the aggregate is left.
    let cover = unwrap (mkPerilCover (usd 150000000) [unwrap (mkSublimit PerilFlood SublimitAnnualAggregate (usd 5000000))])
        first' = worked (occurrence SeparatePerPerilDeductible [wind 10000000, flood 3000000] cover startPolicyPeriod)
        second' = worked (occurrence SeparatePerPerilDeductible [wind 10000000, flood 4000000] cover (claimResultPeriodUse first'))

    it "erodes the aggregate with the flood part of the first occurrence" $ do
      perilRecovery PerilFlood first' `shouldBe` Just (usd 2500000)
      aggregateUsed PerilFlood (claimResultPeriodUse first') `shouldBe` usd 2500000

    it "caps flood in the second occurrence at what is left, and not wind" $ do
      perilRecovery PerilFlood second' `shouldBe` Just (usd 2500000)
      perilRecovery PerilNamedWindstorm second' `shouldBe` Just (usd 6000000)
      claimResultSublimitCappedReduction second' `shouldBe` usd 1000000
      claimResultLimitedBy second' `shouldBe` LimitedByAggregateSublimit
      aggregateUsed PerilFlood (claimResultPeriodUse second') `shouldBe` usd 5000000

    it "reconciles both occurrences" $ do
      claimReconciles first' `shouldBe` True
      claimReconciles second' `shouldBe` True

  describe "aggregates on two perils in the same occurrence" $ do
    -- Wind annual aggregate 20,000,000 and flood annual aggregate 5,000,000. Separate deductibles.
    -- Wind 10,000,000 (net 6,000,000); flood 3,000,000 (net 2,500,000).
    let cover =
          unwrap
            ( mkPerilCover
                (usd 150000000)
                [ unwrap (mkSublimit PerilNamedWindstorm SublimitAnnualAggregate (usd 20000000))
                , unwrap (mkSublimit PerilFlood SublimitAnnualAggregate (usd 5000000))
                ]
            )
        result = worked (occurrence SeparatePerPerilDeductible [wind 10000000, flood 3000000] cover startPolicyPeriod)

    it "erodes each peril's own aggregate and carries both forward" $ do
      aggregateUsed PerilNamedWindstorm (claimResultPeriodUse result) `shouldBe` usd 6000000
      aggregateUsed PerilFlood (claimResultPeriodUse result) `shouldBe` usd 2500000

  describe "separate deductibles on a small loss" $ do
    -- Wind loss 1,000,000 against a 4,000,000 deductible: the insured bears only the loss.
    it "never takes more than the loss of the peril" $ do
      let result = worked (occurrence SeparatePerPerilDeductible [wind 1000000, flood 6000000] openCover startPolicyPeriod)
      perilBorne PerilNamedWindstorm result `shouldBe` Just (usd 1000000)
      perilBorne PerilFlood result `shouldBe` Just (usd 500000)
      claimReconciles result `shouldBe` True

  describe "the programme limit on the combined occurrence" $ do
    -- Programme limit 12,000,000. Separate deductibles. Wind 20,000,000 (net 16,000,000),
    -- flood 10,000,000 (net 9,500,000). Together 25,500,000, capped at 12,000,000.
    let cover = unwrap (mkPerilCover (usd 12000000) [])
        result = worked (occurrence SeparatePerPerilDeductible [wind 20000000, flood 10000000] cover startPolicyPeriod)

    it "caps the combined recovery at the programme limit" $ do
      claimResultNetAfterDeductible result `shouldBe` usd 25500000
      claimResultTotalInsuredRecovery result `shouldBe` usd 12000000
      claimResultSublimitCappedReduction result `shouldBe` usd 13500000
      claimResultLimitedBy result `shouldBe` LimitedByProgrammeLimit

    it "reconciles: 4,500,000 + 13,500,000 + 0 + 0 + 12,000,000 = 30,000,000" $ do
      claimReconciles result `shouldBe` True

  describe "a programme limit that only the combined total reaches" $ do
    -- Programme limit 12,000,000. Separate deductibles. Wind 10,000,000 (net 6,000,000) and
    -- flood 10,000,000 (net 9,500,000). Each is under 12,000,000 on its own, but 15,500,000 together.
    let cover = unwrap (mkPerilCover (usd 12000000) [])
        result = worked (occurrence SeparatePerPerilDeductible [wind 10000000, flood 10000000] cover startPolicyPeriod)

    it "reports the programme limit and cuts the combined recovery" $ do
      map perilOutcomeLimitedBy (claimResultPerilBreakdown result) `shouldBe` [NotLimited, NotLimited]
      claimResultLimitedBy result `shouldBe` LimitedByProgrammeLimit
      claimResultTotalInsuredRecovery result `shouldBe` usd 12000000
      claimResultSublimitCappedReduction result `shouldBe` usd 3500000
      claimReconciles result `shouldBe` True

  describe "a multi-peril occurrence above the tower with an under-signed layer" $ do
    -- Wind 80,000,000 and flood 60,000,000 against a tower that tops out at 100,000,000.
    let result = worked (occurrence HighestDeductibleApplies [wind 80000000, flood 60000000] openCover startPolicyPeriod)

    it "shares through the tower and reconciles to the cent" $ do
      claimResultGrossLoss result `shouldBe` usd 140000000
      claimResultTotalInsuredRecovery result `shouldBe` usd 136000000
      claimResultUninsuredExcess result `shouldBe` usd 36000000
      claimResultTotalMarketRecovery result `shouldBe` usd 100000000
      claimReconciles result `shouldBe` True

  describe "a single-peril claim" $ do
    it "gives the same answer through recoverClaim and recoverOccurrence" $ do
      let single =
            ClaimInput
              { claimInputAccountCurrency = USD
              , claimInputPeril = PerilNamedWindstorm
              , claimInputDateOfLoss = day 2026 9 20
              , claimInputPolicyInception = day 2026 1 1
              , claimInputPolicyExpiry = day 2026 12 31
              , claimInputDeductibleRule = windRule
              , claimInputExposures = schedule
              , claimInputLosses = [lossAt "Location 1" 10000000 0 0]
              , claimInputPerilCover = openCover
              , claimInputPeriodUse = startPolicyPeriod
              , claimInputTower = tower
              }
      let viaOccurrence = worked (occurrence HighestDeductibleApplies [wind 10000000] openCover startPolicyPeriod)
      let viaClaim = unwrap (recoverClaim single)
      claimResultTotalInsuredRecovery viaClaim `shouldBe` usd 6000000
      viaClaim `shouldBe` viaOccurrence
      let viaSeparate = worked (occurrence SeparatePerPerilDeductible [wind 10000000] openCover startPolicyPeriod)
      claimResultDeductibleBorne viaSeparate `shouldBe` claimResultDeductibleBorne viaClaim

  describe "refusals" $ do
    it "refuses an occurrence with no perils" $ do
      refusal (occurrence HighestDeductibleApplies [] openCover startPolicyPeriod) `shouldBe` Just OccurrenceHasNoPerils

    it "refuses the same peril given twice" $ do
      refusal (occurrence HighestDeductibleApplies [flood 1000000, flood 2000000] openCover startPolicyPeriod)
        `shouldBe` Just (PerilAppearsTwice PerilFlood)

    it "refuses a deductible rule written for another peril" $ do
      let wrong = PerilLoss PerilFlood windRule [lossAt "Location 1" 0 1000 0]
      refusal (occurrence HighestDeductibleApplies [wrong] openCover startPolicyPeriod)
        `shouldBe` Just (DeductibleRuleForOtherPeril PerilFlood PerilNamedWindstorm)

    it "refuses a date of loss outside the policy period" $ do
      let late = (occurrence HighestDeductibleApplies [wind 1000000] openCover startPolicyPeriod) {occurrenceInputDateOfLoss = day 2027 2 1}
      refusal late `shouldBe` Just (DateOfLossOutsidePolicyPeriod (day 2027 2 1) (day 2026 1 1) (day 2026 12 31))

  describe "the reconciliation on every combination" $ do
    it "holds for both wordings across a spread of loss sizes" $ do
      let sizes = [0, 1, 600000, 4000000, 4500000, 30000000, 70000000, 150000000, 400000000]
      let results =
            [ worked (occurrence wording [wind windSize, flood floodSize] openCover startPolicyPeriod)
            | wording <- [HighestDeductibleApplies, SeparatePerPerilDeductible]
            , windSize <- sizes
            , floodSize <- sizes
            ]
      all claimReconciles results `shouldBe` True
