{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the nested identifiers: client, placement, MRC, line and so on.
module IdentifiersSpec (spec) where

import Data.Maybe (fromJust)
import Test.Hspec
import Workbench.Identifiers

-- | A sequence number for use in tests. The inputs below are all 1 or more.
number :: Int -> SequenceNumber
number value = fromJust (sequenceNumberFromInt value)

spec :: Spec
spec = do
  describe "sequences" $ do
    it "hands out 1, 2, 3 in order and never repeats" $ do
      let (first, afterFirst) = allocateNumber newSequence
          (second, afterSecond) = allocateNumber afterFirst
          (third, _) = allocateNumber afterSecond
      map sequenceNumberValue [first, second, third] `shouldBe` [1, 2, 3]

    it "refuses zero and negative numbers when reading back stored values" $ do
      sequenceNumberFromInt 0 `shouldBe` Nothing
      sequenceNumberFromInt (-4) `shouldBe` Nothing

  describe "identifier scheme" $ do
    it "is SC- with six digits by default" $ do
      defaultIdScheme `shouldBe` IdScheme {idSchemePrefix = "SC-", idSchemeWidth = 6}

    it "upper-cases a firm's prefix" $ do
      mkIdScheme "ab-" 5 `shouldBe` Right (IdScheme {idSchemePrefix = "AB-", idSchemeWidth = 5})

    it "refuses an empty or over-long prefix" $ do
      mkIdScheme "" 6 `shouldBe` Left (PrefixWrongLength "")
      mkIdScheme "ABCDEFG" 6 `shouldBe` Left (PrefixWrongLength "ABCDEFG")

    it "refuses characters other than A-Z, digits and hyphen" $ do
      mkIdScheme "A_B" 6 `shouldBe` Left (PrefixHasBadCharacters "A_B")

    it "refuses a width outside 1 to 12" $ do
      mkIdScheme "SC-" 0 `shouldBe` Left (WidthOutOfRange 0)
      mkIdScheme "SC-" 13 `shouldBe` Left (WidthOutOfRange 13)

  describe "nested identifiers (the example from the specification)" $ do
    let client = formatClientId defaultIdScheme (number 31)
        placement = formatPlacementId client (number 2)
        mrc = formatMrcId placement (number 1)

    it "formats the client" $ do
      clientIdText client `shouldBe` "SC-000031"

    it "formats the placement inside the client" $ do
      placementIdText placement `shouldBe` "SC-000031-P02"

    it "formats the MRC inside the placement" $ do
      mrcIdText mrc `shouldBe` "SC-000031-P02-M01"

    it "formats a line inside the MRC" $ do
      lineIdText (formatLineId mrc (number 3)) `shouldBe` "SC-000031-P02-M01-L03"

    it "formats a document, a change and an endorsement" $ do
      documentIdText (formatDocumentId placement (number 1)) `shouldBe` "SC-000031-P02-D01"
      changeIdText (formatChangeId placement (number 1)) `shouldBe` "SC-000031-P02-C01"
      endorsementIdText (formatEndorsementId mrc (number 1)) `shouldBe` "SC-000031-P02-M01-E01"

    it "formats a quote request with three digits" $ do
      quoteRequestIdText (formatQuoteRequestId placement (number 1)) `shouldBe` "SC-000031-P02-Q001"

  describe "padding" $ do
    it "never cuts a long number short" $ do
      clientIdText (formatClientId defaultIdScheme (number 1234567)) `shouldBe` "SC-1234567"

    it "formats the record number" $ do
      formatRecordNumber (number 601) `shouldBe` "#601"
