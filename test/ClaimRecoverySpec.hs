{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the claim waterfall. Every figure is worked by hand.
--
-- The tower used throughout (all USD):
--
-- > Layer 1: Primary       25,000,000 xs          0   Alpha 60%  Beta 40%
-- > Layer 2: Excess of Loss 25,000,000 xs 25,000,000   Alpha 50%  Gamma 30%  Delta 20%
-- > Layer 3: Excess of Loss 50,000,000 xs 50,000,000   Epsilon 70%  Zeta 30%
-- > (tower top 100,000,000; programme limit on the peril cover 150,000,000)
--
-- The schedule: Location 1 has Building 40,000,000, BPP 20,000,000 and
-- BI/EE 20,000,000 (TIV 80,000,000); Location 2 has 10,000,000 in total.
-- The policy period is 1 Jan 2026 to 31 Dec 2026.
module ClaimRecoverySpec (spec) where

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

layerOf :: LayerType -> Integer -> Integer -> Layer
layerOf kind limit attachment = unwrap (mkLayer kind (usd limit) (usd attachment))

towerLayerOf :: LayerType -> Integer -> Integer -> [Line] -> TowerLayer
towerLayerOf kind limit attachment lines' = unwrap (mkTowerLayer (layerOf kind limit attachment) lines')

layer1 :: TowerLayer
layer1 = towerLayerOf Primary 25000000 0 [signedLine "Alpha" 60, signedLine "Beta" 40]

layer2 :: TowerLayer
layer2 = towerLayerOf ExcessOfLoss 25000000 25000000 [signedLine "Alpha" 50, signedLine "Gamma" 30, signedLine "Delta" 20]

layer3 :: TowerLayer
layer3 = towerLayerOf ExcessOfLoss 50000000 50000000 [signedLine "Epsilon" 70, signedLine "Zeta" 30]

tower :: [TowerLayer]
tower = [layer1, layer2, layer3]

schedule :: [LocationExposure]
schedule =
  [ unwrap (mkLocationExposure "Location 1" (usd 40000000) (usd 20000000) (usd 20000000))
  , unwrap (mkLocationExposure "Location 2" (usd 5000000) (usd 3000000) (usd 2000000))
  ]

lossAt :: Text -> Integer -> Integer -> Integer -> LocationLoss
lossAt name building bpp timeElement =
  unwrap (mkLocationLoss name (usd building) (usd bpp) (usd timeElement))

flatRule :: Peril -> Integer -> DeductibleRule
flatRule peril amount = unwrap (mkFlatRule peril (usd amount))

openCover :: PerilCover
openCover = unwrap (mkPerilCover (usd 150000000) [])

dayOf :: Integer -> Int -> Int -> Day
dayOf = fromGregorian

-- | A claim with the 2026 period and the standard schedule.
claimWith :: Peril -> DeductibleRule -> [LocationLoss] -> PerilCover -> PolicyPeriodUse -> [TowerLayer] -> ClaimInput
claimWith peril rule losses cover use layers =
  ClaimInput
    { claimInputAccountCurrency = USD
    , claimInputPeril = peril
    , claimInputDateOfLoss = dayOf 2026 6 15
    , claimInputPolicyInception = dayOf 2026 1 1
    , claimInputPolicyExpiry = dayOf 2026 12 31
    , claimInputDeductibleRule = rule
    , claimInputExposures = schedule
    , claimInputLosses = losses
    , claimInputPerilCover = cover
    , claimInputPeriodUse = use
    , claimInputTower = layers
    }

-- | An AOP loss with a 100,000 flat deductible against the standard tower.
aopClaim :: [LocationLoss] -> ClaimInput
aopClaim losses = claimWith PerilAllOtherPerils (flatRule PerilAllOtherPerils 100000) losses openCover startPolicyPeriod tower

worked :: ClaimInput -> ClaimResult
worked input = unwrap (recoverClaim input)

marketTotal :: Text -> ClaimResult -> Maybe Money
marketTotal market result = lookup market (claimResultMarketTotals result)

layerAmounts :: ClaimResult -> [Money]
layerAmounts result = map layerRecoveryAmount (claimResultLayers result)

refusal :: ClaimInput -> Maybe ClaimError
refusal input =
  case recoverClaim input of
    Left err -> Just err
    Right _ -> Nothing

spec :: Spec
spec = do
  describe "a loss that reaches two layers" $ do
    -- Gross 30,000,000. Deductible 100,000. Net 29,900,000.
    -- Layer 1 pays 25,000,000. Layer 2 pays the 4,900,000 above 25,000,000.
    let result = worked (aopClaim [lossAt "Location 1" 30000000 0 0])

    it "takes the deductible off the gross loss first" $ do
      claimResultGrossLoss result `shouldBe` usd 30000000
      claimResultDeductibleBorne result `shouldBe` usd 100000
      claimResultNetAfterDeductible result `shouldBe` usd 29900000

    it "recovers all of the net loss, so nothing is capped or uninsured" $ do
      claimResultTotalInsuredRecovery result `shouldBe` usd 29900000
      claimResultSublimitCappedReduction result `shouldBe` usd 0
      claimResultLimitedBy result `shouldBe` NotLimited
      claimResultUninsuredExcess result `shouldBe` usd 0

    it "fills the lower layer, then the next one up, and leaves the third untouched" $ do
      layerAmounts result `shouldBe` [usd 25000000, usd 4900000, usd 0]

    it "shares layer 1 between Alpha 60% and Beta 40%" $ do
      case claimResultLayers result of
        (first' : _) ->
          map (\m -> (marketRecoveryMarket m, marketRecoveryAmount m)) (layerRecoveryMarkets first')
            `shouldBe` [("Alpha", usd 15000000), ("Beta", usd 10000000)]
        [] -> expectationFailure "no layers in the result"

    it "adds each carrier up across layers" $ do
      -- Alpha: 15,000,000 + 50% of 4,900,000 = 17,450,000
      marketTotal "Alpha" result `shouldBe` Just (usd 17450000)
      marketTotal "Beta" result `shouldBe` Just (usd 10000000)
      marketTotal "Gamma" result `shouldBe` Just (usd 1470000)
      marketTotal "Delta" result `shouldBe` Just (usd 980000)
      marketTotal "Epsilon" result `shouldBe` Just (usd 0)

    it "reconciles every dollar of the gross loss" $ do
      claimReconciles result `shouldBe` True
      claimResultTotalMarketRecovery result `shouldBe` usd 29900000

    it "has no warnings when every layer is signed to 100%" $ do
      claimResultWarnings result `shouldBe` []

  describe "a loss above the top of the tower" $ do
    -- Gross 120,000,000, deductible 100,000, net 119,900,000. The programme
    -- limit is 150,000,000 so nothing is capped, but the tower tops out at
    -- 100,000,000: 19,900,000 is uninsured.
    let result = worked (aopClaim [lossAt "Location 1" 120000000 0 0])

    it "pays every layer in full" $ do
      layerAmounts result `shouldBe` [usd 25000000, usd 25000000, usd 50000000]

    it "shows the excess above the tower as uninsured" $ do
      claimResultUninsuredExcess result `shouldBe` usd 19900000

    it "splits the top layer 70/30" $ do
      marketTotal "Epsilon" result `shouldBe` Just (usd 35000000)
      marketTotal "Zeta" result `shouldBe` Just (usd 15000000)

    it "reconciles: 100,000 + 0 + 19,900,000 + 100,000,000 = 120,000,000" $ do
      claimReconciles result `shouldBe` True

  describe "a loss that sits in a gap in the tower" $ do
    -- Layers 10,000,000 xs 0 and 10,000,000 xs 20,000,000. Loss 25,000,000, no deductible.
    let gapped =
          [ towerLayerOf Primary 10000000 0 [signedLine "Alpha" 100]
          , towerLayerOf ExcessOfLoss 10000000 20000000 [signedLine "Beta" 100]
          ]
        result = worked (claimWith PerilAllOtherPerils (flatRule PerilAllOtherPerils 0) [lossAt "Location 1" 25000000 0 0] openCover startPolicyPeriod gapped)

    it "pays the bottom layer, nothing for the gap, then the part of the upper layer reached" $ do
      layerAmounts result `shouldBe` [usd 10000000, usd 5000000]

    it "leaves the gap with the insured" $ do
      claimResultUninsuredExcess result `shouldBe` usd 10000000
      claimReconciles result `shouldBe` True

  describe "a peril sublimit" $ do
    -- Flood sublimit 10,000,000 per occurrence. Loss 30,000,000, flood deductible 500,000.
    let cover = unwrap (mkPerilCover (usd 150000000) [unwrap (mkSublimit PerilFlood SublimitPerOccurrence (usd 10000000))])
        result = worked (claimWith PerilFlood (flatRule PerilFlood 500000) [lossAt "Location 1" 30000000 0 0] cover startPolicyPeriod tower)

    it "caps the recovery at the sublimit and shows what was cut off" $ do
      claimResultNetAfterDeductible result `shouldBe` usd 29500000
      claimResultTotalInsuredRecovery result `shouldBe` usd 10000000
      claimResultSublimitCappedReduction result `shouldBe` usd 19500000
      claimResultLimitedBy result `shouldBe` LimitedByOccurrenceSublimit

    it "runs only the capped amount up the tower" $ do
      layerAmounts result `shouldBe` [usd 10000000, usd 0, usd 0]
      marketTotal "Alpha" result `shouldBe` Just (usd 6000000)
      marketTotal "Beta" result `shouldBe` Just (usd 4000000)

    it "reconciles: 500,000 + 19,500,000 + 0 + 10,000,000 = 30,000,000" $ do
      claimResultUninsuredExcess result `shouldBe` usd 0
      claimReconciles result `shouldBe` True

  describe "a programme limit lower than the tower" $ do
    let cover = unwrap (mkPerilCover (usd 40000000) [])
        result = worked (claimWith PerilAllOtherPerils (flatRule PerilAllOtherPerils 0) [lossAt "Location 1" 60000000 0 0] cover startPolicyPeriod tower)

    it "caps the recovery at the programme limit" $ do
      claimResultTotalInsuredRecovery result `shouldBe` usd 40000000
      claimResultSublimitCappedReduction result `shouldBe` usd 20000000
      claimResultLimitedBy result `shouldBe` LimitedByProgrammeLimit
      layerAmounts result `shouldBe` [usd 25000000, usd 15000000, usd 0]
      claimReconciles result `shouldBe` True

  describe "an annual aggregate" $ do
    -- Flood annual aggregate 12,000,000. First loss 8,000,000, second 8,000,000.
    let cover = unwrap (mkPerilCover (usd 150000000) [unwrap (mkSublimit PerilFlood SublimitAnnualAggregate (usd 12000000))])
        floodClaim use = claimWith PerilFlood (flatRule PerilFlood 0) [lossAt "Location 1" 8000000 0 0] cover use tower
        first' = worked (floodClaim startPolicyPeriod)
        second' = worked (floodClaim (claimResultPeriodUse first'))

    it "pays the first loss in full and erodes the aggregate" $ do
      claimResultTotalInsuredRecovery first' `shouldBe` usd 8000000
      aggregateUsed PerilFlood (claimResultPeriodUse first') `shouldBe` usd 8000000

    it "pays the second loss only up to what remains" $ do
      claimResultTotalInsuredRecovery second' `shouldBe` usd 4000000
      claimResultSublimitCappedReduction second' `shouldBe` usd 4000000
      claimResultLimitedBy second' `shouldBe` LimitedByAggregateSublimit
      aggregateUsed PerilFlood (claimResultPeriodUse second') `shouldBe` usd 12000000

    it "starts a renewed period with the full aggregate again" $ do
      let renewed = worked (floodClaim startPolicyPeriod)
      claimResultTotalInsuredRecovery renewed `shouldBe` usd 8000000

    it "reconciles both losses" $ do
      claimReconciles first' `shouldBe` True
      claimReconciles second' `shouldBe` True

  describe "a percentage deductible" $ do
    -- Named Windstorm, 5% of combined location TIV. Location 1 TIV is 80,000,000, so 4,000,000.
    -- Location 2 is not damaged and is not charged. Loss at Location 1: 10,000,000 + 2,000,000 + 3,000,000.
    let rule = unwrap (mkPercentageRule PerilNamedWindstorm (Percent 5) BaseCombinedLocationTiv Nothing Nothing CapPerUnitLocation)
        result = worked (claimWith PerilNamedWindstorm rule [lossAt "Location 1" 10000000 2000000 3000000] openCover startPolicyPeriod tower)

    it "charges the percentage on the damaged location only" $ do
      claimResultGrossLoss result `shouldBe` usd 15000000
      claimResultDeductibleBorne result `shouldBe` usd 4000000
      claimResultNetAfterDeductible result `shouldBe` usd 11000000

    it "runs the net loss up the tower and reconciles" $ do
      layerAmounts result `shouldBe` [usd 11000000, usd 0, usd 0]
      claimReconciles result `shouldBe` True

  describe "a deductible larger than the loss" $ do
    it "recovers nothing and the insured bears the whole loss" $ do
      let result = worked (claimWith PerilAllOtherPerils (flatRule PerilAllOtherPerils 500000) [lossAt "Location 1" 200000 0 0] openCover startPolicyPeriod tower)
      claimResultDeductibleBorne result `shouldBe` usd 200000
      claimResultTotalInsuredRecovery result `shouldBe` usd 0
      claimResultTotalMarketRecovery result `shouldBe` usd 0
      claimReconciles result `shouldBe` True

  describe "splitting a layer's recovery between carriers" $ do
    -- 40% / 30% / 30% of 0.05: each rounds to 0.02 (the 0.015 rounds up),
    -- which adds to 0.06, so the largest line (40%) gives back one cent.
    let oddLayer = towerLayerOf Primary 1000 0 [signedLine "Alpha" 40, signedLine "Beta" 30, signedLine "Gamma" 30]
        result = worked (claimWith PerilAllOtherPerils (flatRule PerilAllOtherPerils 0) [unwrap (mkLocationLoss "Location 1" (Money 0.05) (usd 0) (usd 0))] openCover startPolicyPeriod [oddLayer])

    it "pays out exactly the layer's recovery, to the cent" $ do
      marketTotal "Alpha" result `shouldBe` Just (Money 0.01)
      marketTotal "Beta" result `shouldBe` Just (Money 0.02)
      marketTotal "Gamma" result `shouldBe` Just (Money 0.02)
      claimResultTotalMarketRecovery result `shouldBe` Money 0.05
      claimReconciles result `shouldBe` True

  describe "a layer that is signed below 100% (several liability)" $ do
    -- Layer 25,000,000 xs 0 signed Alpha 60% only. Loss 10,000,000, no deductible.
    -- Alpha pays 60% of 10,000,000 = 6,000,000; the other 4,000,000 is unplaced.
    let underSigned = towerLayerOf Primary 25000000 0 [signedLine "Alpha" 60]
        result = worked (claimWith PerilAllOtherPerils (flatRule PerilAllOtherPerils 0) [lossAt "Location 1" 10000000 0 0] openCover startPolicyPeriod [underSigned])

    it "warns" $ do
      claimResultWarnings result `shouldBe` [LayerNotFullySigned (usd 0) (usd 25000000) (Percent 60)]

    it "makes each market pay only its signed share of the layer loss" $ do
      marketTotal "Alpha" result `shouldBe` Just (usd 6000000)
      claimResultTotalMarketRecovery result `shouldBe` usd 6000000

    it "keeps the unsigned 40% with the insured as unplaced retention" $ do
      claimResultUnplacedRetention result `shouldBe` usd 4000000
      claimResultUninsuredExcess result `shouldBe` usd 0
      map layerRecoveryUnplaced (claimResultLayers result) `shouldBe` [usd 4000000]

    it "reconciles: 0 + 0 + 0 + 4,000,000 + 6,000,000 = 10,000,000" $ do
      claimReconciles result `shouldBe` True

  describe "two carriers on an under-signed layer" $ do
    -- Alpha 45% and Beta 30% (75% signed) on a loss of 10,000,001.
    -- Placed = 75% of 10,000,001 = 7,500,000.75; Alpha 4,500,000.45, Beta 3,000,000.30.
    let partly = towerLayerOf Primary 25000000 0 [signedLine "Alpha" 45, signedLine "Beta" 30]
        result = worked (claimWith PerilAllOtherPerils (flatRule PerilAllOtherPerils 0) [lossAt "Location 1" 10000001 0 0] openCover startPolicyPeriod [partly])

    it "splits the placed part by signed share, to the cent" $ do
      marketTotal "Alpha" result `shouldBe` Just (Money 4500000.45)
      marketTotal "Beta" result `shouldBe` Just (Money 3000000.30)
      claimResultUnplacedRetention result `shouldBe` Money 2500000.25
      claimReconciles result `shouldBe` True

  describe "a loss above the tower with an under-signed layer" $ do
    -- Layers 1 and 2 are fully signed, layer 3 is signed 70% (Epsilon only).
    -- Loss 120,000,000, no deductible: layer 3 loss 50,000,000, Epsilon pays 35,000,000,
    -- unplaced 15,000,000, uninsured above the tower 20,000,000.
    let partlyTop = towerLayerOf ExcessOfLoss 50000000 50000000 [signedLine "Epsilon" 70]
        result = worked (claimWith PerilAllOtherPerils (flatRule PerilAllOtherPerils 0) [lossAt "Location 1" 120000000 0 0] openCover startPolicyPeriod [layer1, layer2, partlyTop])

    it "keeps the two kinds of retention apart and reconciles" $ do
      claimResultUnplacedRetention result `shouldBe` usd 15000000
      claimResultUninsuredExcess result `shouldBe` usd 20000000
      claimResultTotalMarketRecovery result `shouldBe` usd 85000000
      claimReconciles result `shouldBe` True

  describe "the order of the tower" $ do
    it "does not depend on the order the layers are given in" $ do
      let losses = [lossAt "Location 1" 60000000 0 0]
      let forwards = worked (aopClaim losses)
      let backwards = worked ((aopClaim losses) {claimInputTower = reverse tower})
      layerAmounts backwards `shouldBe` layerAmounts forwards

  describe "refusals" $ do
    let losses = [lossAt "Location 1" 1000000 0 0]

    it "refuses a layer with nobody signed on it" $ do
      let unsigned = unwrap (mkLine "Alpha" FollowLine (Percent 50))
      case mkTowerLayer (layerOf Primary 1000 0) [unsigned] of
        Left (LayerHasNoSignedLines attachment limit) -> do
          attachment `shouldBe` usd 0
          limit `shouldBe` usd 1000
        other -> expectationFailure ("expected a refusal, got " ++ show other)

    it "refuses a date of loss before inception and after expiry" $ do
      let early = (aopClaim losses) {claimInputDateOfLoss = dayOf 2025 12 31}
      let late = (aopClaim losses) {claimInputDateOfLoss = dayOf 2027 1 1}
      refusal early `shouldBe` Just (DateOfLossOutsidePolicyPeriod (dayOf 2025 12 31) (dayOf 2026 1 1) (dayOf 2026 12 31))
      refusal late `shouldBe` Just (DateOfLossOutsidePolicyPeriod (dayOf 2027 1 1) (dayOf 2026 1 1) (dayOf 2026 12 31))

    it "accepts a loss on the first and the last day of the period" $ do
      refusal ((aopClaim losses) {claimInputDateOfLoss = dayOf 2026 1 1}) `shouldBe` Nothing
      refusal ((aopClaim losses) {claimInputDateOfLoss = dayOf 2026 12 31}) `shouldBe` Nothing

    it "refuses a policy period that ends before it starts" $ do
      let backwards = (aopClaim losses) {claimInputPolicyInception = dayOf 2026 12 31, claimInputPolicyExpiry = dayOf 2026 1 1}
      refusal backwards `shouldBe` Just (PolicyPeriodBackwards (dayOf 2026 12 31) (dayOf 2026 1 1))

    it "refuses a deductible rule written for another peril" $ do
      let wrong = (aopClaim losses) {claimInputPeril = PerilFlood}
      refusal wrong `shouldBe` Just (DeductibleRuleForOtherPeril PerilFlood PerilAllOtherPerils)

    it "refuses two stacked layers on the same slice" $ do
      -- Two Excess of Loss layers on 25,000,000 xs 25,000,000 would pay the same loss twice.
      let twin = towerLayerOf ExcessOfLoss 25000000 25000000 [signedLine "Delta" 100]
      refusal ((aopClaim losses) {claimInputTower = [layer1, layer2, twin]})
        `shouldBe` Just (TowerLayersOverlap (usd 25000000) (usd 50000000) (usd 25000000))

    it "refuses a Quota Share at 100% on top of a Primary, which would pay the same loss twice" $ do
      -- A Primary 25,000,000 xs 0 and a Quota Share 10,000,000 xs 0, both taking all of the slice, total 200%.
      let shareLayer = towerLayerOf QuotaShare 10000000 0 [signedLine "Delta" 100]
      refusal ((aopClaim losses) {claimInputTower = [layer1, shareLayer]})
        `shouldBe` Just (TowerSliceOversubscribed (usd 0) (usd 10000000) (Percent 200))

    it "refuses a layer in another currency, because nothing is converted" $ do
      let canadian = unwrap (mkTowerLayer (setLayerCurrency USD CAD (layerOf Primary 25000000 0)) [signedLine "Alpha" 100])
      refusal ((aopClaim losses) {claimInputTower = [canadian]})
        `shouldBe` Just (LayerInOtherCurrency USD (usd 0) (usd 25000000))

    it "passes on a refusal from the deductible, such as a loss at an unknown location" $ do
      let unknown = (aopClaim losses) {claimInputLosses = [lossAt "Location 9" 1000 0 0]}
      case refusal unknown of
        Just (ClaimDeductibleProblem _) -> pure ()
        other -> expectationFailure ("expected a deductible refusal, got " ++ show other)

  describe "the reconciliation on every scenario" $ do
    it "holds for a spread of loss sizes against the tower" $ do
      let sizes = [0, 1, 99999, 100000, 100001, 24999999, 25100000, 50100000, 100100000, 149900000, 150100000, 300000000]
      let results = [worked (aopClaim [lossAt "Location 1" size 0 0]) | size <- sizes]
      all claimReconciles results `shouldBe` True
