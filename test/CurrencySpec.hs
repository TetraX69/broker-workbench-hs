{-# LANGUAGE OverloadedStrings #-}

-- | Tests for currency inheritance: account, then layer, then section.
module CurrencySpec (spec) where

import Test.Hspec
import Workbench.Currency

spec :: Spec
spec = do
  describe "currency codes" $ do
    it "round-trips every known currency" $ do
      map (parseCurrencyCode . currencyCode) [minBound .. maxBound]
        `shouldBe` map Just [minBound .. maxBound]

    it "ignores letter case and spaces" $ do
      parseCurrencyCode " cad " `shouldBe` Just CAD

    it "refuses an unknown code" $ do
      parseCurrencyCode "XYZ" `shouldBe` Nothing

    it "starts new accounts in US dollars" $ do
      defaultAccountCurrency `shouldBe` USD

  describe "inheritance" $ do
    it "follows the account when nothing is chosen" $ do
      resolveCurrency CAD InheritedCurrency `shouldBe` CAD

    it "uses its own currency when one is set" $ do
      resolveCurrency CAD (OwnCurrency USD) `shouldBe` USD

    it "choosing the inherited currency clears the override" $ do
      chooseCurrency CAD CAD `shouldBe` InheritedCurrency

    it "choosing a different currency sets an override" $ do
      chooseCurrency CAD USD `shouldBe` OwnCurrency USD

    it "tidies an override that now equals the account currency" $ do
      tidyCurrencySetting USD (OwnCurrency USD) `shouldBe` InheritedCurrency

    it "keeps a genuine override when the account currency changes" $ do
      tidyCurrencySetting CAD (OwnCurrency USD) `shouldBe` OwnCurrency USD

    it "knows which rows are marked own" $ do
      isOwnCurrency InheritedCurrency `shouldBe` False
      isOwnCurrency (OwnCurrency EUR) `shouldBe` True

  describe "programme currency (never converted)" $ do
    it "has no currency when there are no layers" $ do
      programmeCurrency [] `shouldBe` NoCurrency

    it "is a single currency when all layers agree" $ do
      programmeCurrency [USD, USD, USD] `shouldBe` SingleCurrency USD

    it "is mixed when layers differ" $ do
      programmeCurrency [USD, CAD, USD] `shouldBe` MixedCurrencies
