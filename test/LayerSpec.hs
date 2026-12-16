{-# LANGUAGE OverloadedStrings #-}

-- | Tests for layers, layer groups and the programme limit.
module LayerSpec (spec) where

import Test.Hspec
import Workbench.Currency
import Workbench.Layer
import Workbench.Money

-- | A layer for use in tests. Every call below uses valid figures.
layerOf :: LayerType -> Integer -> Integer -> Layer
layerOf kind limit attachment =
  case mkLayer kind (Money (fromInteger limit)) (Money (fromInteger attachment)) of
    Right layer -> layer
    Left problem -> error ("test layer refused: " ++ show problem)

million :: Integer -> Integer
million count = count * 1000000

spec :: Spec
spec = do
  describe "building a layer" $ do
    it "accepts a $25m xs $25m excess layer" $ do
      let layer = layerOf ExcessOfLoss (million 25) (million 25)
      layerLimit layer `shouldBe` Money 25000000
      layerAttachment layer `shouldBe` Money 25000000
      layerTop layer `shouldBe` Money 50000000

    it "refuses a limit of zero or less" $ do
      mkLayer Primary (Money 0) (Money 0) `shouldBe` Left (LimitMustBePositive (Money 0))
      mkLayer Primary (Money (-5)) (Money 0) `shouldBe` Left (LimitMustBePositive (Money (-5)))

    it "refuses a negative attachment" $ do
      mkLayer ExcessOfLoss (Money 1000) (Money (-1))
        `shouldBe` Left (AttachmentCannotBeNegative (Money (-1)))

    it "makes Primary and Quota Share attach at zero" $ do
      mkLayer Primary (Money 1000) (Money 500) `shouldBe` Left (MustAttachAtZero Primary (Money 500))
      mkLayer QuotaShare (Money 1000) (Money 500) `shouldBe` Left (MustAttachAtZero QuotaShare (Money 500))

    it "lets a Deductible Buy Down attach above zero, next to the primary" $ do
      let layer = layerOf DeductibleBuyDown (million 1) (million 5)
      layerType layer `shouldBe` DeductibleBuyDown

  describe "the layer type is the broker's choice" $ do
    it "keeps the selected type whatever the limit and attachment look like" $ do
      -- A 100m limit at zero looks like a primary, but the broker chose Quota Share.
      layerType (layerOf QuotaShare (million 100) 0) `shouldBe` QuotaShare

    it "warns, without refusing, about an Excess of Loss attaching at zero" $ do
      let layer = layerOf ExcessOfLoss (million 10) 0
      layerWarnings layer `shouldBe` [ExcessOfLossAttachesAtZero]

    it "has no warning for an ordinary excess layer" $ do
      layerWarnings (layerOf ExcessOfLoss (million 10) (million 10)) `shouldBe` []

    it "reads the four type names brokers use" $ do
      map parseLayerType ["Quota Share", "primary", "Excess of Loss", "XOL", "DBD", "Deductible Buy Down", "nonsense"]
        `shouldBe` [Just QuotaShare, Just Primary, Just ExcessOfLoss, Just ExcessOfLoss, Just DeductibleBuyDown, Just DeductibleBuyDown, Nothing]

    it "round-trips every label through the parser" $ do
      map (parseLayerType . layerTypeLabel) [minBound .. maxBound] `shouldBe` map Just [minBound .. maxBound]

  describe "layer currency" $ do
    it "follows the account until given its own" $ do
      let layer = layerOf Primary (million 25) 0
      layerCurrency CAD layer `shouldBe` CAD
      layerCurrency CAD (setLayerCurrency CAD USD layer) `shouldBe` USD

    it "clears the override when the account currency is chosen again" $ do
      let layer = setLayerCurrency CAD CAD (setLayerCurrency CAD USD (layerOf Primary (million 25) 0))
      layerCurrencySetting layer `shouldBe` InheritedCurrency

  describe "programme limit" $ do
    it "is zero with no layers" $ do
      programmeLimit [] `shouldBe` Money 0

    it "is the limit of a single layer" $ do
      programmeLimit [layerOf Primary (million 25) 0] `shouldBe` Money 25000000

    it "adds up a contiguous tower: 25 + 25 xs 25 + 50 xs 50 = 100m" $ do
      let tower =
            [ layerOf Primary (million 25) 0
            , layerOf ExcessOfLoss (million 25) (million 25)
            , layerOf ExcessOfLoss (million 50) (million 50)
            ]
      programmeLimit tower `shouldBe` Money 100000000

    it "does not depend on the order the layers are listed in" $ do
      let tower =
            [ layerOf ExcessOfLoss (million 50) (million 50)
            , layerOf Primary (million 25) 0
            , layerOf ExcessOfLoss (million 25) (million 25)
            ]
      programmeLimit tower `shouldBe` Money 100000000

    it "adds a top-up bought above the programme: 500m plus 200m xs 500m is 700m" $ do
      let tower = [layerOf Primary (million 500) 0, layerOf ExcessOfLoss (million 200) (million 500)]
      programmeLimit tower `shouldBe` Money 700000000

    it "extends to the top of a layer that attaches inside the programme" $ do
      let tower = [layerOf Primary (million 50) 0, layerOf ExcessOfLoss (million 50) (million 25)]
      programmeLimit tower `shouldBe` Money 75000000

    it "does not double-count a layer wholly inside the programme" $ do
      let tower = [layerOf Primary (million 100) 0, layerOf ExcessOfLoss (million 10) (million 20)]
      programmeLimit tower `shouldBe` Money 100000000

  describe "programme total and currency" $ do
    let primary = layerOf Primary (million 25) 0
        excess = layerOf ExcessOfLoss (million 25) (million 25)

    it "has no total with no layers" $ do
      programmeTotal USD [] `shouldBe` NoLayers

    it "is labelled with the one currency when all layers agree" $ do
      programmeTotal CAD [primary, excess] `shouldBe` InOneCurrency CAD (Money 50000000)

    it "says mixed currencies, not converted, when a layer has its own currency" $ do
      let usdLayer = setLayerCurrency CAD USD excess
      programmeTotal CAD [primary, usdLayer] `shouldBe` MixedNotConverted

    it "treats an override equal to the account currency as no override" $ do
      programmeTotal USD [primary, setLayerCurrency USD USD excess]
        `shouldBe` InOneCurrency USD (Money 50000000)

  describe "layer groups" $ do
    it "puts layers with the same type, limit and attachment in one group" $ do
      let primaryA = layerOf Primary (million 25) 0
          primaryB = layerOf Primary (million 25) 0
          excess = layerOf ExcessOfLoss (million 25) (million 25)
          grouped = groupByLayerGroup id [primaryA, excess, primaryB]
      map (length . snd) grouped `shouldBe` [2, 1]

    it "keeps different types apart even with the same limit and attachment" $ do
      let first = layerOf Primary (million 25) 0
          second = layerOf QuotaShare (million 25) 0
      length (groupByLayerGroup id [first, second]) `shouldBe` 2

    it "gives a layer's group key from its type, limit and attachment" $ do
      let key = layerGroupKey (layerOf ExcessOfLoss (million 25) (million 25))
      key `shouldBe` LayerGroupKey ExcessOfLoss (Money 25000000) (Money 25000000)
