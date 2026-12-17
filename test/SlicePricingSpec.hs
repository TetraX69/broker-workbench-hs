{-# LANGUAGE OverloadedStrings #-}

-- | Tests for pricing a layer that covers only a share of its slice, and for
-- the amber note when the shares on a slice add up to less than 100%.
-- Every figure is worked by hand.
module SlicePricingSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Pricing
import Workbench.Validation

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

pct :: Integer -> Percent
pct = Percent . fromInteger

layerShared :: LayerType -> Integer -> Integer -> Percent -> Layer
layerShared kind limit attachment share =
  unwrap (mkLayer kind (usd limit) (usd attachment) >>= setLayerSliceShare share)

signedLine :: Text -> Integer -> Line
signedLine market share =
  unwrap
    ( do
        line <- mkLine market FollowLine (pct share)
        setSignedShare False (pct share) line
    )

quotaShare20 :: Layer
quotaShare20 = layerShared QuotaShare 50000000 0 (pct 20)

spec :: Spec
spec = do
  describe "the effective layer limit" $ do
    it "is the limit for a layer that covers all of its slice" $ do
      effectiveLayerLimit (unwrap (mkLayer Primary (usd 25000000) (usd 0))) `shouldBe` usd 25000000

    it "is 10,000,000 for a 20% Quota Share across 50,000,000" $ do
      effectiveLayerLimit quotaShare20 `shouldBe` usd 10000000

    it "is 20,000,000 for an 80% Primary of 25,000,000" $ do
      effectiveLayerLimit (layerShared Primary 25000000 0 (pct 80)) `shouldBe` usd 20000000

    it "rounds to the cent, an exact half away from zero" $ do
      -- 33.335% of 100.00 is 33.335, which rounds to 33.34.
      let layer = unwrap (mkLayer Primary (Money 100) (usd 0) >>= setLayerSliceShare (Percent 33.335))
      effectiveLayerLimit layer `shouldBe` Money 33.34

    it "does not change the layer's own limit, which is still the band" $ do
      layerLimit quotaShare20 `shouldBe` usd 50000000

  describe "rate on line for a layer with a slice share" $ do
    it "is worked on the participating limit: 200,000 on 10,000,000 is 2%" $ do
      layerRateOnLine (usd 200000) quotaShare20 `shouldBe` Just (Percent 2)

    it "is not worked on the whole band, which would say 0.4%" $ do
      rateOnLine (usd 200000) (layerLimit quotaShare20) `shouldBe` Just (Percent 0.4)

    it "is premium over limit for a layer at 100%" $ do
      layerRateOnLine (usd 572000) (unwrap (mkLayer Primary (usd 25000000) (usd 0))) `shouldBe` Just (Percent 2.288)

    it "rounds to four places" $ do
      layerRateOnLine (usd 1) (layerShared Primary 1000 0 (pct 30)) `shouldBe` Just (Percent 0.3333)

    it "is Nothing when the participating limit rounds down to nothing" $ do
      let sliver = unwrap (mkLayer Primary (Money 0.01) (usd 0) >>= setLayerSliceShare (Percent 0.01))
      effectiveLayerLimit sliver `shouldBe` usd 0
      layerRateOnLine (usd 1000) sliver `shouldBe` Nothing

  describe "the worked hybrid tower" $ do
    -- 20% Quota Share on 50,000,000, 80% Primary 25,000,000 xs 0, 80% Excess 25,000,000 xs 25,000,000.
    let hybridLayers = [quotaShare20, layerShared Primary 25000000 0 (pct 80), layerShared ExcessOfLoss 25000000 25000000 (pct 80)]

    it "participates in 10,000,000, 20,000,000 and 20,000,000" $ do
      map effectiveLayerLimit hybridLayers `shouldBe` [usd 10000000, usd 20000000, usd 20000000]

    it "adds up to the 50,000,000 band, twice over only when the slices are added separately" $ do
      -- Quota Share 10m + Primary 20m + Excess 20m = 50m: the shares fill the band exactly once.
      sumMoney (map effectiveLayerLimit hybridLayers) `shouldBe` usd 50000000

    it "gives equal rates on line when the premium follows the share" $ do
      layerRateOnLine (usd 200000) (hybridLayers !! 0) `shouldBe` Just (Percent 2)
      layerRateOnLine (usd 400000) (hybridLayers !! 1) `shouldBe` Just (Percent 2)

    it "has no under-subscribed slice" $ do
      towerWarnings hybridLayers `shouldBe` []

  describe "an empty tower" $ do
    it "has no warnings" $ do
      towerWarnings [] `shouldBe` []

  describe "the MRC premium for a layer with a slice share" $ do
    -- The 100% premium is the premium for the layer's own participating slice.
    let terms = unwrap (mkMrcTerms (usd 200000) (pct 10))

    it "places all of it for a line signed at 100%" $ do
      mrcPlacementPremiumPlaced (placeMrc terms [signedLine "Alpha" 100]) `shouldBe` usd 200000

    it "places each market's signed share of it, as for any layer" $ do
      mrcPlacementPremiumPlaced (placeMrc terms [signedLine "Alpha" 60, signedLine "Beta" 25]) `shouldBe` usd 170000

  describe "the amber note for an under-subscribed slice" $ do
    it "names the band and total when 20% and 70% cover the same 25,000,000" $ do
      let layers = [layerShared QuotaShare 25000000 0 (pct 20), layerShared Primary 25000000 0 (pct 70)]
      towerWarnings layers `shouldBe` [SliceUnderSubscribed (usd 0) (usd 25000000) (pct 90)]

    it "gives one note for neighbouring bands with the same total" $ do
      let layers = [quotaShare20, layerShared Primary 25000000 0 (pct 70), layerShared ExcessOfLoss 25000000 25000000 (pct 70)]
      towerWarnings layers `shouldBe` [SliceUnderSubscribed (usd 0) (usd 50000000) (pct 90)]

    it "gives a note for each band when the totals differ" $ do
      let layers = [quotaShare20, layerShared Primary 25000000 0 (pct 70), layerShared ExcessOfLoss 25000000 25000000 (pct 60)]
      towerWarnings layers
        `shouldBe` [SliceUnderSubscribed (usd 0) (usd 25000000) (pct 90), SliceUnderSubscribed (usd 25000000) (usd 50000000) (pct 80)]

    it "notes a slice that is only just under 100%" $ do
      let layers = [layerShared QuotaShare 25000000 0 (pct 20), layerShared Primary 25000000 0 (Percent 79.5)]
      towerWarnings layers `shouldBe` [SliceUnderSubscribed (usd 0) (usd 25000000) (Percent 99.5)]

    it "notes a lone Quota Share, because the rest of the loss stays with the insured" $ do
      towerWarnings [quotaShare20] `shouldBe` [SliceUnderSubscribed (usd 0) (usd 50000000) (pct 20)]

    it "says nothing when every slice is covered to 100%" $ do
      let layers = [quotaShare20, layerShared Primary 25000000 0 (pct 80), layerShared ExcessOfLoss 25000000 25000000 (pct 80)]
      towerWarnings layers `shouldBe` []

    it "says nothing about a plain tower of layers at 100%" $ do
      towerWarnings [layerShared Primary 25000000 0 (pct 100), layerShared ExcessOfLoss 25000000 25000000 (pct 100)] `shouldBe` []

    it "says nothing about a gap with no layer in it" $ do
      towerWarnings [layerShared Primary 25000000 0 (pct 100), layerShared ExcessOfLoss 25000000 50000000 (pct 100)] `shouldBe` []

    it "keeps separate notes for bands that are not next to each other" $ do
      let layers = [layerShared Primary 25000000 0 (pct 70), layerShared ExcessOfLoss 25000000 50000000 (pct 70)]
      towerWarnings layers
        `shouldBe` [SliceUnderSubscribed (usd 0) (usd 25000000) (pct 70), SliceUnderSubscribed (usd 50000000) (usd 75000000) (pct 70)]

    it "does not note a slice that is over 100%, which is refused instead" $ do
      towerWarnings [layerShared Primary 25000000 0 (pct 100), layerShared QuotaShare 25000000 0 (pct 20)] `shouldBe` []

    it "does not change the single-layer warnings, which look at one layer only" $ do
      layerWarnings quotaShare20 `shouldBe` []
      layerWarnings (layerShared ExcessOfLoss 25000000 0 (pct 50)) `shouldBe` [ExcessOfLossAttachesAtZero]

    it "does not stop the tower: it is an amber note, never blocking" $ do
      let note = LayerNote (SliceUnderSubscribed (usd 0) (usd 25000000) (pct 90))
      severityOf note `shouldBe` SeverityWarning
      isBlocking note `shouldBe` False

    it "explains the band and the total in plain words" $ do
      let text = explain (LayerNote (SliceUnderSubscribed (usd 0) (usd 25000000) (pct 90)))
      text `shouldSatisfy` T.isInfixOf "90%"
      text `shouldSatisfy` T.isInfixOf "stays with the insured"
      text `shouldSatisfy` T.isInfixOf "Nothing is blocked"
