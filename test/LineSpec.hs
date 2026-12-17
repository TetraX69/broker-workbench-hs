{-# LANGUAGE OverloadedStrings #-}

-- | Tests for market lines, above all: a signed share is never more than the
-- written share, and an indication or lapsed quote cannot be signed.
module LineSpec (spec) where

import Data.Time (Day, fromGregorian)
import Test.Hspec
import Workbench.Line
import TestHelpers (unwrap)
import Workbench.Money

today :: Day
today = fromGregorian 2026 12 15

-- | A firm Lead line written at the given share.
leadAt :: Rational -> Line
leadAt written =
  case mkLine "Fairholt Syndicates Ltd" LeadLine (Percent (fromRational written)) of
    Right line -> line
    Left problem -> error ("test line refused: " ++ show problem)

shareOf :: Rational -> Percent
shareOf points = Percent (fromRational points)

spec :: Spec
spec = do
  describe "a new line" $ do
    it "starts firm, unsigned and written" $ do
      let line = leadAt 30
      lineWritten line `shouldBe` Percent 30
      lineSigned line `shouldBe` Percent 0
      lineSignedByHand line `shouldBe` False
      lineFirmness line `shouldBe` FirmLine
      lineStatus line `shouldBe` StatusWritten
      lineValidUntil line `shouldBe` Nothing

    it "needs a market name" $ do
      mkLine "  " LeadLine (Percent 10) `shouldBe` Left MarketNameMissing

    it "needs a written share above zero and no more than 100" $ do
      mkLine "A" LeadLine (Percent 0) `shouldBe` Left (WrittenMustBeMoreThanZero (Percent 0))
      mkLine "A" LeadLine (Percent 100.5) `shouldBe` Left (ShareOutOfRange (PercentOutOfRange 100.5))

    it "allows written shares that total over 100% across lines (over-placement)" $ do
      -- Each line is fine on its own; there is no limit on the total here.
      length [leadAt 60, leadAt 60, leadAt 60] `shouldBe` 3

  describe "signed is never more than written" $ do
    it "refuses a signed share of 55% on a line written at 30%" $ do
      setSignedShare True (shareOf 55) (leadAt 30) `shouldBe` Left (SignedAboveWritten (shareOf 55) (shareOf 30))

    it "refuses the same through signByHand" $ do
      signByHand today (shareOf 55) (leadAt 30) `shouldBe` Left (SignedAboveWritten (shareOf 55) (shareOf 30))

    it "allows a signed share equal to the written share" $ do
      fmap lineSigned (setSignedShare False (shareOf 30) (leadAt 30)) `shouldBe` Right (shareOf 30)

    it "refuses decreasing the written share below the signed share" $ do
      let signed = unwrap (signByHand today (shareOf 20) (leadAt 30))
      setWritten (shareOf 10) signed `shouldBe` Left (WrittenBelowSigned (shareOf 10) (shareOf 20))

    it "allows decreasing the written share once the signed share is decreased first" $ do
      let signed = unwrap (signByHand today (shareOf 20) (leadAt 30))
          smaller = unwrap (signByHand today (shareOf 10) signed)
      fmap lineWritten (setWritten (shareOf 10) smaller) `shouldBe` Right (shareOf 10)

    it "refuses a negative or over-100 signed share" $ do
      setSignedShare True (shareOf (-1)) (leadAt 30) `shouldBe` Left (ShareOutOfRange (PercentOutOfRange (-1)))
      setSignedShare True (shareOf 101) (leadAt 30) `shouldBe` Left (ShareOutOfRange (PercentOutOfRange 101))

  describe "signing by hand" $ do
    it "marks the line as signed by hand and as Signed" $ do
      let line = unwrap (signByHand today (shareOf 25) (leadAt 30))
      lineSigned line `shouldBe` shareOf 25
      lineSignedByHand line `shouldBe` True
      lineStatus line `shouldBe` StatusSigned

    it "treats zero as clearing the signed share" $ do
      let signed = unwrap (signByHand today (shareOf 25) (leadAt 30))
          cleared = unwrap (signByHand today (shareOf 0) signed)
      lineSigned cleared `shouldBe` Percent 0
      lineSignedByHand cleared `shouldBe` False
      lineStatus cleared `shouldBe` StatusWritten

    it "clearSigned removes the share and the by-hand mark" $ do
      let signed = unwrap (signByHand today (shareOf 25) (leadAt 30))
          cleared = clearSigned signed
      (lineSigned cleared, lineSignedByHand cleared, lineStatus cleared)
        `shouldBe` (Percent 0, False, StatusWritten)

  describe "indications and lapsed quotes" $ do
    it "cannot be signed when the line is an indication" $ do
      let indication = unwrap (setFirmness IndicationOnly (leadAt 30))
      signByHand today (shareOf 10) indication `shouldBe` Left (CannotSign IsIndication)
      setSignedShare False (shareOf 10) indication `shouldBe` Left IndicationCannotBeSigned

    it "cannot be signed after its validity date" $ do
      let line = unwrap (setValidUntil (Just (fromGregorian 2026 12 14)) (leadAt 30))
      signByHand today (shareOf 10) line
        `shouldBe` Left (CannotSign (ValidityLapsed (fromGregorian 2026 12 14)))

    it "can still be signed on the day it is valid until" $ do
      let line = unwrap (setValidUntil (Just today) (leadAt 30))
      fmap lineSigned (signByHand today (shareOf 10) line) `shouldBe` Right (shareOf 10)

    it "does not stop clearing a signed share, whatever the validity" $ do
      let line = unwrap (setValidUntil (Just (fromGregorian 2020 1 1)) (leadAt 30))
      fmap lineSigned (signByHand today (shareOf 0) line) `shouldBe` Right (Percent 0)

    it "cannot become an indication while it has a signed share" $ do
      let signed = unwrap (signByHand today (shareOf 10) (leadAt 30))
      setFirmness IndicationOnly signed `shouldBe` Left IndicationCannotBeSigned

    it "reports why a line cannot be signed" $ do
      let indication = unwrap (setFirmness IndicationOnly (leadAt 30))
      noSignReason today indication `shouldBe` Just IsIndication
      noSignReason today (leadAt 30) `shouldBe` Nothing

  describe "NTU lines" $ do
    it "lose their signed share and cannot be changed" $ do
      let signed = unwrap (signByHand today (shareOf 10) (leadAt 30))
          ntu = markNotTakenUp signed
      lineSigned ntu `shouldBe` Percent 0
      lineStatus ntu `shouldBe` StatusNotTakenUp
      isActiveLine ntu `shouldBe` False
      signByHand today (shareOf 5) ntu `shouldBe` Left (LineIsNotActive StatusNotTakenUp)
      setWritten (shareOf 5) ntu `shouldBe` Left (LineIsNotActive StatusNotTakenUp)
