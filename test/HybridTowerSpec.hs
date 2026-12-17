{-# LANGUAGE OverloadedStrings #-}

-- | Tests for a vertical Quota Share running alongside a stack of excess
-- layers. Every figure is worked by hand.
--
-- The worked tower (all USD):
--
-- > Quota Share      50,000,000 xs          0   20% of the slice   Alpha 60%  Beta 40%
-- > Primary          25,000,000 xs          0   80% of the slice   Delta 90%   (10% unplaced)
-- > Excess of Loss   25,000,000 xs 25,000,000   80% of the slice   Echo 100%
--
-- The programme limit is 50,000,000, not 100,000,000: the Quota Share's band
-- is the same 50,000,000 the stack covers.
module HybridTowerSpec (spec) where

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

pct :: Integer -> Percent
pct = Percent . fromInteger

signedLine :: Text -> Integer -> Line
signedLine market share =
  unwrap
    ( do
        line <- mkLine market FollowLine (pct share)
        setSignedShare False (pct share) line
    )

-- | A layer with a slice share.
layerShared :: LayerType -> Integer -> Integer -> Percent -> Layer
layerShared kind limit attachment share =
  unwrap (mkLayer kind (usd limit) (usd attachment) >>= setLayerSliceShare share)

towerShared :: LayerType -> Integer -> Integer -> Percent -> [Line] -> TowerLayer
towerShared kind limit attachment share lines' = unwrap (mkTowerLayer (layerShared kind limit attachment share) lines')

quotaShare20, primary80, excess80 :: TowerLayer
quotaShare20 = towerShared QuotaShare 50000000 0 (pct 20) [signedLine "Alpha" 60, signedLine "Beta" 40]
primary80 = towerShared Primary 25000000 0 (pct 80) [signedLine "Delta" 90]
excess80 = towerShared ExcessOfLoss 25000000 25000000 (pct 80) [signedLine "Echo" 100]

hybrid :: [TowerLayer]
hybrid = [quotaShare20, primary80, excess80]

schedule :: [LocationExposure]
schedule = [unwrap (mkLocationExposure "Location 1" (usd 90000000) (usd 0) (usd 0))]

-- | An AOP claim with a flat deductible (the figure given) against a tower.
claimOf :: Integer -> Money -> [TowerLayer] -> ClaimInput
claimOf deductible gross layers =
  ClaimInput
    { claimInputAccountCurrency = USD
    , claimInputPeril = PerilAllOtherPerils
    , claimInputDateOfLoss = fromGregorian 2026 6 15
    , claimInputPolicyInception = fromGregorian 2026 1 1
    , claimInputPolicyExpiry = fromGregorian 2026 12 31
    , claimInputDeductibleRule = unwrap (mkFlatRule PerilAllOtherPerils (usd deductible))
    , claimInputExposures = schedule
    , claimInputLosses = [unwrap (mkLocationLoss "Location 1" gross (usd 0) (usd 0))]
    , claimInputPerilCover = unwrap (mkPerilCover (usd 150000000) [])
    , claimInputPeriodUse = startPolicyPeriod
    , claimInputTower = layers
    }

worked :: ClaimInput -> ClaimResult
worked input = unwrap (recoverClaim input)

refusal :: ClaimInput -> Maybe ClaimError
refusal input =
  case recoverClaim input of
    Left err -> Just err
    Right _ -> Nothing

layerAmountsOf :: ClaimResult -> [Money]
layerAmountsOf = map layerRecoveryAmount . claimResultLayers

-- | The layer recovery at a position, lowest attachment first.
layerAt :: Int -> ClaimResult -> LayerRecovery
layerAt position result =
  case drop position (claimResultLayers result) of
    (found : _) -> found
    [] -> error "the test asked for a layer the claim does not have"

-- | A claim on the worked tower with a 100,000 deductible.
hybridClaim :: Money -> ClaimResult
hybridClaim gross = worked (claimOf 100000 gross hybrid)

spec :: Spec
spec = do
  describe "a slice share on a layer" $ do
    it "is 100% unless the broker sets less" $ do
      layerSliceShare (unwrap (mkLayer Primary (usd 25000000) (usd 0))) `shouldBe` pct 100

    it "can be any share above nil up to 100%" $ do
      let layer = unwrap (mkLayer QuotaShare (usd 50000000) (usd 0))
      fmap layerSliceShare (setLayerSliceShare (pct 20) layer) `shouldBe` Right (pct 20)
      fmap layerSliceShare (setLayerSliceShare (Percent 0.01) layer) `shouldBe` Right (Percent 0.01)
      fmap layerSliceShare (setLayerSliceShare (pct 100) layer) `shouldBe` Right (pct 100)

    it "refuses nil, a negative share, or more than 100%" $ do
      let layer = unwrap (mkLayer QuotaShare (usd 50000000) (usd 0))
      setLayerSliceShare (pct 0) layer `shouldBe` Left (SliceShareOutOfRange (pct 0))
      setLayerSliceShare (pct (-5)) layer `shouldBe` Left (SliceShareOutOfRange (pct (-5)))
      setLayerSliceShare (Percent 100.01) layer `shouldBe` Left (SliceShareOutOfRange (Percent 100.01))

  describe "the programme limit with a vertical Quota Share" $ do
    let layers = map towerLayerLayer hybrid

    it "does not count the Quota Share's band on top of the stack" $ do
      programmeLimit layers `shouldBe` usd 50000000

    it "is the same whatever order the layers are listed in" $ do
      programmeLimit (reverse layers) `shouldBe` usd 50000000
      programmeLimit (drop 1 layers ++ take 1 layers) `shouldBe` usd 50000000

    it "still adds a top-up layer above the band" $ do
      let topUp = layerShared ExcessOfLoss 50000000 50000000 (pct 100)
      programmeLimit (layers ++ [topUp]) `shouldBe` usd 100000000

  describe "the slices of a tower" $ do
    it "cuts the hybrid tower at 0, 25m and 50m" $ do
      sliceSegments (map towerLayerLayer hybrid) `shouldBe` [(usd 0, usd 25000000), (usd 25000000, usd 50000000)]

    it "finds no slice over 100% when 20% + 80% share each slice" $ do
      firstOversubscribedSlice (map towerLayerLayer hybrid) `shouldBe` Nothing

    it "names the lowest slice that is over 100%, and its total" $ do
      let over = [layerShared QuotaShare 50000000 0 (pct 30), layerShared Primary 25000000 0 (pct 80)]
      firstOversubscribedSlice over `shouldBe` Just (usd 0, usd 25000000, pct 110)

  describe "the worked hybrid tower: a loss of 40,000,000 after a 100,000 deductible" $ do
    -- Gross 40,100,000; deductible 100,000; recovery 40,000,000.
    -- Slice 0 to 25m: loss 25,000,000, Quota Share 20% = 5,000,000, Primary 80% = 20,000,000.
    -- Slice 25m to 50m: loss 15,000,000, Quota Share 20% = 3,000,000, Excess 80% = 12,000,000.
    let result = hybridClaim (usd 40100000)

    it "splits each slice between the Quota Share and the stack" $ do
      layerAmountsOf result `shouldBe` [usd 8000000, usd 20000000, usd 12000000]

    it "gives the Quota Share exactly its 20% of the whole loss" $ do
      take 1 (layerAmountsOf result) `shouldBe` [usd 8000000]

    it "shares the Quota Share between Alpha and Beta by signed share" $ do
      let quota = layerAt 0 result
      map (\market -> (marketRecoveryMarket market, marketRecoveryAmount market)) (layerRecoveryMarkets quota)
        `shouldBe` [("Alpha", usd 4800000), ("Beta", usd 3200000)]
      layerRecoveryUnplaced quota `shouldBe` usd 0

    it "leaves the Primary's unsigned 10% as unplaced retention" $ do
      let primary = layerAt 1 result
      map marketRecoveryAmount (layerRecoveryMarkets primary) `shouldBe` [usd 18000000]
      layerRecoveryUnplaced primary `shouldBe` usd 2000000
      claimResultUnplacedRetention result `shouldBe` usd 2000000

    it "pays the whole recovery to the layers, so nothing is uninsured" $ do
      claimResultTotalInsuredRecovery result `shouldBe` usd 40000000
      claimResultUninsuredExcess result `shouldBe` usd 0

    it "adds the markets up across the layers" $ do
      claimResultMarketTotals result
        `shouldBe` [("Alpha", usd 4800000), ("Beta", usd 3200000), ("Delta", usd 18000000), ("Echo", usd 12000000)]
      claimResultTotalMarketRecovery result `shouldBe` usd 38000000

    it "accounts for every dollar" $ do
      -- 100,000 deductible + 2,000,000 unplaced + 38,000,000 markets = 40,100,000.
      claimReconciles result `shouldBe` True

    it "warns that the Primary is signed under 100%" $ do
      claimResultWarnings result `shouldBe` [LayerNotFullySigned (usd 0) (usd 25000000) (pct 90)]

  describe "losses in other parts of the tower" $ do
    it "a loss inside the first slice: 20% to the Quota Share, 80% to the Primary" $ do
      -- Recovery 10,000,000: Quota Share 2,000,000, Primary 8,000,000, Excess nothing.
      let result = hybridClaim (usd 10100000)
      layerAmountsOf result `shouldBe` [usd 2000000, usd 8000000, usd 0]
      claimReconciles result `shouldBe` True

    it "a loss through the top of the band: the Quota Share's top is the stack's top" $ do
      -- Recovery 50,000,000: Quota Share 10,000,000, Primary 20,000,000, Excess 20,000,000.
      let result = hybridClaim (usd 50100000)
      layerAmountsOf result `shouldBe` [usd 10000000, usd 20000000, usd 20000000]
      claimResultUninsuredExcess result `shouldBe` usd 0
      claimReconciles result `shouldBe` True

    it "a loss above the top of the tower: the excess is uninsured" $ do
      -- Recovery 60,000,000: the layers pay what falls in 0 to 50m, and 10,000,000 is uninsured.
      let result = hybridClaim (usd 60100000)
      layerAmountsOf result `shouldBe` [usd 10000000, usd 20000000, usd 20000000]
      claimResultUninsuredExcess result `shouldBe` usd 10000000
      claimReconciles result `shouldBe` True

    it "a loss that does not reach the Excess layer leaves it paying nothing" $ do
      let result = hybridClaim (usd 25100000)
      layerAmountsOf result `shouldBe` [usd 5000000, usd 20000000, usd 0]

  describe "several liability on the Quota Share" $ do
    it "records the unsigned part of the Quota Share's 20% as unplaced" $ do
      -- Quota Share signed 50% only: of its 8,000,000, Alpha pays 4,000,000 and 4,000,000 is unplaced.
      let halfSigned = towerShared QuotaShare 50000000 0 (pct 20) [signedLine "Alpha" 50]
          result = hybridWith [halfSigned, primary80, excess80]
      map marketRecoveryAmount (layerRecoveryMarkets (layerAt 0 result)) `shouldBe` [usd 4000000]
      layerRecoveryUnplaced (layerAt 0 result) `shouldBe` usd 4000000
      -- Plus the Primary's 2,000,000.
      claimResultUnplacedRetention result `shouldBe` usd 6000000
      claimReconciles result `shouldBe` True

  describe "a slice that the shares do not fully cover" $ do
    it "leaves the uncovered share with the insured as uninsured excess" $ do
      -- Only the 20% Quota Share is placed: 80% of the 40,000,000 recovery is uninsured.
      let result = worked (claimOf 100000 (usd 40100000) [quotaShare20])
      layerAmountsOf result `shouldBe` [usd 8000000]
      claimResultUninsuredExcess result `shouldBe` usd 32000000
      claimReconciles result `shouldBe` True

  describe "splitting a slice to the cent" $ do
    -- A 50% Quota Share and a 50% Primary on a loss of one cent: rounding each
    -- half up would pay two cents. The slice is split once, so it pays one.
    let halfQuota = towerShared QuotaShare 50000000 0 (pct 50) [signedLine "Alpha" 100]
        halfPrimary = towerShared Primary 25000000 0 (pct 50) [signedLine "Delta" 100]
        tiny = worked (claimOf 0 (Money 0.01) [halfQuota, halfPrimary])

    it "never pays more than the recovery" $ do
      sumMoney (layerAmountsOf tiny) `shouldBe` Money 0.01
      claimResultUninsuredExcess tiny `shouldBe` usd 0

    it "settles the odd cent the way every other split does: the earlier of two equal shares absorbs the rounding" $ do
      -- Each half rounds up to a cent (two cents in all); the extra cent comes off the earlier share.
      layerAmountsOf tiny `shouldBe` [Money 0, Money 0.01]

    it "still accounts for every cent" $ do
      claimReconciles tiny `shouldBe` True

    it "reconciles on awkward amounts and shares" $ do
      let thirds = [towerShared QuotaShare 50000000 0 (Percent 33.335) [signedLine "Alpha" 100], towerShared Primary 25000000 0 (Percent 66.665) [signedLine "Delta" 100]]
          amounts = [Money 0.07, Money 1.01, Money 33.33, Money 12345.67, Money 9999999.99]
      [claimReconciles (worked (claimOf 0 amount thirds)) | amount <- amounts] `shouldBe` replicate 5 True
      [sumMoney (layerAmountsOf (worked (claimOf 0 amount thirds))) | amount <- amounts] `shouldBe` amounts

  describe "refusing a tower that takes more than 100% of a slice" $ do
    it "refuses a 20% Quota Share with a 100% Primary and a 100% Excess" $ do
      let fullPrimary = towerShared Primary 25000000 0 (pct 100) [signedLine "Delta" 100]
      refusal (claimOf 100000 (usd 1000000) [quotaShare20, fullPrimary])
        `shouldBe` Just (TowerSliceOversubscribed (usd 0) (usd 25000000) (pct 120))

    it "refuses a slice that is only just over 100%" $ do
      let barely = towerShared Primary 25000000 0 (Percent 80.5) [signedLine "Delta" 100]
      refusal (claimOf 100000 (usd 1000000) [quotaShare20, barely])
        `shouldBe` Just (TowerSliceOversubscribed (usd 0) (usd 25000000) (Percent 100.5))

    it "refuses the oversubscription on an upper slice too" $ do
      let fullExcess = towerShared ExcessOfLoss 25000000 25000000 (pct 100) [signedLine "Echo" 100]
      refusal (claimOf 100000 (usd 1000000) [quotaShare20, primary80, fullExcess])
        `shouldBe` Just (TowerSliceOversubscribed (usd 25000000) (usd 50000000) (pct 120))

    it "refuses two Quota Shares that total more than 100%" $ do
      let first' = towerShared QuotaShare 50000000 0 (pct 60) [signedLine "Alpha" 100]
          second = towerShared QuotaShare 50000000 0 (pct 60) [signedLine "Beta" 100]
      refusal (claimOf 100000 (usd 1000000) [first', second])
        `shouldBe` Just (TowerSliceOversubscribed (usd 0) (usd 50000000) (pct 120))

    it "accepts two Quota Shares that total exactly 100%" $ do
      let first' = towerShared QuotaShare 50000000 0 (pct 60) [signedLine "Alpha" 100]
          second = towerShared QuotaShare 50000000 0 (pct 40) [signedLine "Beta" 100]
      refusal (claimOf 100000 (usd 1000000) [first', second]) `shouldBe` Nothing

    it "still refuses two overlapping Excess of Loss layers, whatever their shares" $ do
      let upper = towerShared ExcessOfLoss 25000000 25000000 (pct 30) [signedLine "Echo" 100]
          twin = towerShared ExcessOfLoss 25000000 25000000 (pct 30) [signedLine "Foxtrot" 100]
      refusal (claimOf 100000 (usd 1000000) [primary80, upper, twin])
        `shouldBe` Just (TowerLayersOverlap (usd 25000000) (usd 50000000) (usd 25000000))

    it "still refuses an Excess of Loss that overlaps the Primary" $ do
      let overlapping = towerShared ExcessOfLoss 25000000 10000000 (pct 20) [signedLine "Echo" 100]
      refusal (claimOf 100000 (usd 1000000) [primary80, overlapping])
        `shouldBe` Just (TowerLayersOverlap (usd 0) (usd 25000000) (usd 10000000))

  describe "a tower with no Quota Share" $ do
    it "pays exactly as before: each layer takes the loss in its own slice" $ do
      let plain = [towerShared Primary 25000000 0 (pct 100) [signedLine "Delta" 100], towerShared ExcessOfLoss 25000000 25000000 (pct 100) [signedLine "Echo" 100]]
          result = worked (claimOf 100000 (usd 40100000) plain)
      layerAmountsOf result `shouldBe` [usd 25000000, usd 15000000]
      claimReconciles result `shouldBe` True

-- | A claim of 40,100,000 gross with a 100,000 deductible on a given tower.
hybridWith :: [TowerLayer] -> ClaimResult
hybridWith layers = worked (claimOf 100000 (usd 40100000) layers)
