{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the overall policy aggregate. Every figure is worked by hand.
--
-- The programme limit is 50,000,000 per occurrence and the policy has an
-- overall aggregate of 60,000,000 for the period. The tower is
--
-- > Layer 1: Primary        25,000,000 xs          0   Alpha 60%  Beta 40%
-- > Layer 2: Excess of Loss 25,000,000 xs 25,000,000   Alpha 50%  Gamma 30%  Delta 20%
--
-- and Location 1 has Building 40,000,000, BPP 20,000,000, BI/EE 20,000,000.
module PolicyAggregateSpec (spec) where

import Data.Text (Text)
import Data.Time (fromGregorian)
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
  ]

schedule :: [LocationExposure]
schedule = [unwrap (mkLocationExposure "Location 1" (usd 40000000) (usd 20000000) (usd 20000000))]

baseCover :: PerilCover
baseCover = unwrap (mkPerilCover (usd 50000000) [])

coverWithAggregate :: PerilCover
coverWithAggregate = unwrap (withOverallPolicyAggregate (usd 60000000) baseCover)

-- | An AOP claim for a building loss with the given flat deductible.
claimFor :: PerilCover -> PolicyPeriodUse -> Integer -> Integer -> ClaimInput
claimFor cover use building deductible =
  ClaimInput
    { claimInputAccountCurrency = USD
    , claimInputPeril = PerilAllOtherPerils
    , claimInputDateOfLoss = fromGregorian 2026 6 15
    , claimInputPolicyInception = fromGregorian 2026 1 1
    , claimInputPolicyExpiry = fromGregorian 2026 12 31
    , claimInputDeductibleRule = unwrap (mkFlatRule PerilAllOtherPerils (usd deductible))
    , claimInputExposures = schedule
    , claimInputLosses = [unwrap (mkLocationLoss "Location 1" (usd building) (usd 0) (usd 0))]
    , claimInputPerilCover = cover
    , claimInputPeriodUse = use
    , claimInputTower = tower
    }

worked :: ClaimInput -> ClaimResult
worked input = unwrap (recoverClaim input)

marketTotal :: Text -> ClaimResult -> Maybe Money
marketTotal market result = lookup market (claimResultMarketTotals result)

spec :: Spec
spec = do
  describe "putting an overall aggregate on a cover" $ do
    it "has none unless one is added" $ do
      perilCoverOverallAggregate baseCover `shouldBe` Nothing
      overallAggregateRemaining baseCover startPolicyPeriod `shouldBe` Nothing

    it "keeps the aggregate once added" $ do
      perilCoverOverallAggregate coverWithAggregate `shouldBe` Just (usd 60000000)
      overallAggregateRemaining coverWithAggregate startPolicyPeriod `shouldBe` Just (usd 60000000)

    it "accepts an aggregate equal to the programme limit" $ do
      withOverallPolicyAggregate (usd 50000000) baseCover `shouldSatisfy` isRight'

    it "refuses an aggregate below the programme limit" $ do
      withOverallPolicyAggregate (Money 49999999.99) baseCover
        `shouldBe` Left (OverallAggregateBelowProgrammeLimit (Money 49999999.99) (usd 50000000))

    it "refuses a nil or negative aggregate" $ do
      withOverallPolicyAggregate (usd 0) baseCover `shouldBe` Left (OverallAggregateMustBePositive (usd 0))
      withOverallPolicyAggregate (usd (-1)) baseCover `shouldBe` Left (OverallAggregateMustBePositive (usd (-1)))

    it "holds the aggregate to the cent" $ do
      let cover = unwrap (withOverallPolicyAggregate (Money 60000000.004) baseCover)
      perilCoverOverallAggregate cover `shouldBe` Just (usd 60000000)

  describe "claims in one policy year" $ do
    -- Claim 1: 30,000,000 building loss, no deductible: all 30,000,000 paid.
    -- Claim 2: 40,000,000 loss: only 30,000,000 of the aggregate is left.
    -- Claim 3: 20,000,000 loss: nothing is left.
    let first' = worked (claimFor coverWithAggregate startPolicyPeriod 30000000 0)
        second' = worked (claimFor coverWithAggregate (claimResultPeriodUse first') 40000000 0)
        third = worked (claimFor coverWithAggregate (claimResultPeriodUse second') 20000000 0)

    it "pays the first claim in full and erodes the aggregate" $ do
      claimResultTotalInsuredRecovery first' `shouldBe` usd 30000000
      claimResultOverallAggregateReduction first' `shouldBe` usd 0
      claimResultLimitedBy first' `shouldBe` NotLimited
      overallAggregateUsed (claimResultPeriodUse first') `shouldBe` usd 30000000
      overallAggregateRemaining coverWithAggregate (claimResultPeriodUse first') `shouldBe` Just (usd 30000000)

    it "shares the first claim through the tower" $ do
      map layerRecoveryAmount (claimResultLayers first') `shouldBe` [usd 25000000, usd 5000000]
      marketTotal "Alpha" first' `shouldBe` Just (usd 17500000)
      marketTotal "Beta" first' `shouldBe` Just (usd 10000000)
      marketTotal "Gamma" first' `shouldBe` Just (usd 1500000)
      marketTotal "Delta" first' `shouldBe` Just (usd 1000000)

    it "cuts the second claim to what is left and shows the cut" $ do
      claimResultNetAfterDeductible second' `shouldBe` usd 40000000
      claimResultTotalInsuredRecovery second' `shouldBe` usd 30000000
      claimResultOverallAggregateReduction second' `shouldBe` usd 10000000
      claimResultSublimitCappedReduction second' `shouldBe` usd 0
      claimResultLimitedBy second' `shouldBe` LimitedByOverallPolicyAggregate
      overallAggregateUsed (claimResultPeriodUse second') `shouldBe` usd 60000000
      overallAggregateRemaining coverWithAggregate (claimResultPeriodUse second') `shouldBe` Just (usd 0)

    it "pays nothing on the third claim once the aggregate is exhausted" $ do
      claimResultTotalInsuredRecovery third `shouldBe` usd 0
      claimResultOverallAggregateReduction third `shouldBe` usd 20000000
      claimResultTotalMarketRecovery third `shouldBe` usd 0
      overallAggregateUsed (claimResultPeriodUse third) `shouldBe` usd 60000000

    it "reconciles to the cent on every claim" $ do
      claimReconciles first' `shouldBe` True
      claimReconciles second' `shouldBe` True
      claimReconciles third `shouldBe` True

    it "accounts for the cut in the reconciliation: 40,000,000 = 10,000,000 cut + 30,000,000 paid" $ do
      sumMoney [claimResultOverallAggregateReduction second', claimResultTotalMarketRecovery second']
        `shouldBe` claimResultGrossLoss second'

    it "starts a renewed period with the full aggregate again" $ do
      let renewed = worked (claimFor coverWithAggregate startPolicyPeriod 40000000 0)
      claimResultTotalInsuredRecovery renewed `shouldBe` usd 40000000
      claimResultOverallAggregateReduction renewed `shouldBe` usd 0

  describe "the deductible and the aggregate" $ do
    -- Claim A: 41,000,000 loss, 1,000,000 deductible, so 40,000,000 paid.
    -- Claim B: 30,000,000 loss, 1,000,000 deductible, so 29,000,000 net; 20,000,000 is left.
    let claimA = worked (claimFor coverWithAggregate startPolicyPeriod 41000000 1000000)
        claimB = worked (claimFor coverWithAggregate (claimResultPeriodUse claimA) 30000000 1000000)

    it "erodes the aggregate by what the programme paid, not by the deductible" $ do
      overallAggregateUsed (claimResultPeriodUse claimA) `shouldBe` usd 40000000

    it "caps the second claim at what is left" $ do
      claimResultDeductibleBorne claimB `shouldBe` usd 1000000
      claimResultNetAfterDeductible claimB `shouldBe` usd 29000000
      claimResultOverallAggregateReduction claimB `shouldBe` usd 9000000
      claimResultTotalInsuredRecovery claimB `shouldBe` usd 20000000
      marketTotal "Alpha" claimB `shouldBe` Just (usd 12000000)
      marketTotal "Beta" claimB `shouldBe` Just (usd 8000000)

    it "reconciles: 30,000,000 = 1,000,000 deductible + 9,000,000 cut + 20,000,000 paid" $ do
      claimReconciles claimA `shouldBe` True
      claimReconciles claimB `shouldBe` True

  describe "a policy with no overall aggregate" $ do
    let result = worked (claimFor baseCover startPolicyPeriod 40000000 0)

    it "behaves as before" $ do
      claimResultOverallAggregateReduction result `shouldBe` usd 0
      claimResultTotalInsuredRecovery result `shouldBe` usd 40000000
      claimReconciles result `shouldBe` True

    it "leaves the period untouched" $ do
      claimResultPeriodUse result `shouldBe` startPolicyPeriod

  describe "the programme limit and the aggregate together" $ do
    -- A 55,000,000 loss against a 50,000,000 programme limit: the programme
    -- limit cuts 5,000,000. With 10,000,000 of the aggregate used, 50,000,000
    -- is left and does not bite. With 30,000,000 used, 30,000,000 is left and does.
    let used10 = claimResultPeriodUse (worked (claimFor coverWithAggregate startPolicyPeriod 10000000 0))
        used30 = claimResultPeriodUse (worked (claimFor coverWithAggregate startPolicyPeriod 30000000 0))

    it "reports the programme limit when the aggregate has room" $ do
      let result = worked (claimFor coverWithAggregate used10 55000000 0)
      claimResultSublimitCappedReduction result `shouldBe` usd 5000000
      claimResultOverallAggregateReduction result `shouldBe` usd 0
      claimResultTotalInsuredRecovery result `shouldBe` usd 50000000
      claimResultLimitedBy result `shouldBe` LimitedByProgrammeLimit
      claimReconciles result `shouldBe` True

    it "keeps the two cuts apart when both bite" $ do
      let result = worked (claimFor coverWithAggregate used30 55000000 0)
      claimResultSublimitCappedReduction result `shouldBe` usd 5000000
      claimResultOverallAggregateReduction result `shouldBe` usd 20000000
      claimResultTotalInsuredRecovery result `shouldBe` usd 30000000
      claimResultLimitedBy result `shouldBe` LimitedByOverallPolicyAggregate
      claimReconciles result `shouldBe` True

  describe "an aggregate that is exactly used up" $ do
    it "pays the last dollar and cuts nothing" $ do
      let first' = worked (claimFor coverWithAggregate startPolicyPeriod 30000000 0)
          second' = worked (claimFor coverWithAggregate (claimResultPeriodUse first') 30000000 0)
      claimResultTotalInsuredRecovery second' `shouldBe` usd 30000000
      claimResultOverallAggregateReduction second' `shouldBe` usd 0
      claimResultLimitedBy second' `shouldBe` NotLimited
      overallAggregateRemaining coverWithAggregate (claimResultPeriodUse second') `shouldBe` Just (usd 0)

  describe "with a per-peril aggregate as well" $ do
    it "erodes both aggregates by the same recovery" $ do
      let floodCover =
            unwrap
              ( do
                  sub <- mkSublimit PerilFlood SublimitAnnualAggregate (usd 12000000)
                  cover <- mkPerilCover (usd 50000000) [sub]
                  withOverallPolicyAggregate (usd 60000000) cover
              )
          floodClaim =
            (claimFor floodCover startPolicyPeriod 8000000 0)
              { claimInputPeril = PerilFlood
              , claimInputDeductibleRule = unwrap (mkFlatRule PerilFlood (usd 0))
              }
          result = worked floodClaim
      aggregateUsed PerilFlood (claimResultPeriodUse result) `shouldBe` usd 8000000
      overallAggregateUsed (claimResultPeriodUse result) `shouldBe` usd 8000000
      claimReconciles result `shouldBe` True

isRight' :: Either a b -> Bool
isRight' result =
  case result of
    Right _ -> True
    Left _ -> False
