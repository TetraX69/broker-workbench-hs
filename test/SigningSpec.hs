{-# LANGUAGE OverloadedStrings #-}

-- | Tests for pro-rata signing and the signed-to-order check. The worked
-- figures come from the prototype's own signing rules; the golden test in
-- "PlacementGoldenSpec" checks the same rules against the UAT book.
module SigningSpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Line
import Workbench.Money
import Workbench.Signing

today :: Day
today = fromGregorian 2026 12 15

-- | A firm line with the given market and written share.
written :: Text -> Rational -> Line
written market share = unwrap (mkLine market FollowLine (Percent (fromRational share)))

shareOf :: Rational -> Percent
shareOf points = Percent (fromRational points)

order :: Rational -> Percent
order points = unwrap (mkOrder (fromRational points))

signedOf :: [Line] -> [Percent]
signedOf = map lineSigned

spec :: Spec
spec = do
  describe "mkOrder" $ do
    it "accepts more than 0 and up to 100" $ do
      mkOrder 100 `shouldBe` Right (Percent 100)
      mkOrder 0.0001 `shouldBe` Right (Percent 0.0001)

    it "refuses zero, negatives and more than 100" $ do
      mkOrder 0 `shouldBe` Left (OrderOutOfRange 0)
      mkOrder (-5) `shouldBe` Left (OrderOutOfRange (-5))
      mkOrder 100.01 `shouldBe` Left (OrderOutOfRange 100.01)

  describe "totals" $ do
    let marketLines = [written "A" 60, written "B" 60, written "C" 40]

    it "adds written shares, including over-placement above 100%" $ do
      writtenTotal marketLines `shouldBe` Percent 160

    it "adds signed shares" $ do
      let signed = unwrap (signProRata today (order 100) marketLines)
      signedTotal signed `shouldBe` Percent 100

    it "does not count NTU lines as offered" $ do
      writtenTotal [written "A" 60, markNotTakenUp (written "B" 60)] `shouldBe` Percent 60

  describe "capacity secured" $ do
    it "counts firm lines and sets indications apart" $ do
      let indication = unwrap (setFirmness IndicationOnly (written "B" 25))
          marketLines = [written "A" 50, indication]
      capacitySecured today marketLines `shouldBe` Percent 50
      indicationTotal today marketLines `shouldBe` Percent 25

    it "sets a lapsed quote apart from capacity" $ do
      let lapsed = unwrap (setValidUntil (Just (fromGregorian 2026 12 1)) (written "B" 25))
      capacitySecured today [written "A" 50, lapsed] `shouldBe` Percent 50
      indicationTotal today [written "A" 50, lapsed] `shouldBe` Percent 25

  describe "sign pro rata" $ do
    it "signs 50% and 50% to an order of 100% as written" $ do
      let signed = unwrap (signProRata today (order 100) [written "A" 50, written "B" 50])
      signedOf signed `shouldBe` [Percent 50, Percent 50]

    it "scales over-placed lines down in proportion" $ do
      -- 40 + 40 written, order 50: each signs 25.
      let signed = unwrap (signProRata today (order 50) [written "A" 40, written "B" 40])
      signedOf signed `shouldBe` [Percent 25, Percent 25]

    it "never signs a line above what it wrote, even if the order is larger" $ do
      let signed = unwrap (signProRata today (order 100) [written "A" 30, written "B" 30])
      signedOf signed `shouldBe` [Percent 30, Percent 30]

    it "gives the rounding difference to the largest line (the UAT example)" $ do
      -- 30 / 22.5 / 22.5 / 20 / 17.5 written (112.5%), order 100%.
      -- Rounded to four places the shares total 100.0001, so the
      -- largest line (30) gives back 0.0001.
      let marketLines = [written "A" 30, written "B" 22.5, written "C" 22.5, written "D" 20, written "E" 17.5]
          signed = unwrap (signProRata today (order 100) marketLines)
      signedOf signed
        `shouldBe` [Percent 26.6666, Percent 20, Percent 20, Percent 17.7778, Percent 15.5556]
      signedTotal signed `shouldBe` Percent 100

    it "gives a tie in size to the earlier line" $ do
      -- Three lines of 40 written, order 100: each 33.3333, total 99.9999,
      -- so the first of the equal largest lines takes +0.0001.
      let signed = unwrap (signProRata today (order 100) [written "A" 40, written "B" 40, written "C" 40])
      signedOf signed `shouldBe` [Percent 33.3334, Percent 33.3333, Percent 33.3333]
      signedTotal signed `shouldBe` Percent 100

    it "keeps a hand-typed share and shares the remainder" $ do
      -- Lead typed at 30; the other four share the remaining 70 pro rata.
      let lead = unwrap (signByHand today (shareOf 30) (written "A" 30))
          others = [written "B" 22.5, written "C" 22.5, written "D" 20, written "E" 17.5]
          signed = unwrap (signProRata today (order 100) (lead : others))
      signedOf signed
        `shouldBe` [Percent 30, Percent 19.0909, Percent 19.0909, Percent 16.9697, Percent 14.8485]
      map lineSignedByHand signed `shouldBe` [True, False, False, False, False]
      signedTotal signed `shouldBe` Percent 100

    it "leaves the others at zero when the hand-typed share already fills the order" $ do
      let lead = unwrap (signByHand today (shareOf 100) (written "A" 100))
          signed = unwrap (signProRata today (order 100) [lead, written "B" 50])
      signedOf signed `shouldBe` [Percent 100, Percent 0]

    it "does not sign an indication, or a lapsed quote" $ do
      let indication = unwrap (setFirmness IndicationOnly (written "B" 50))
          lapsed = unwrap (setValidUntil (Just (fromGregorian 2026 12 1)) (written "C" 50))
          signed = unwrap (signProRata today (order 100) [written "A" 50, indication, lapsed])
      signedOf signed `shouldBe` [Percent 50, Percent 0, Percent 0]

    it "clears an earlier signed share on a line that can no longer be signed" $ do
      let first = unwrap (signProRata today (order 100) [written "A" 50, written "B" 50])
          later = unwrap (setValidUntil (Just (fromGregorian 2026 12 1)) (first !! 1))
          again = unwrap (signProRata today (order 100) (take 1 first ++ [later]))
      signedOf again `shouldBe` [Percent 50, Percent 0]
      lineStatus (again !! 1) `shouldBe` StatusWritten

    it "leaves NTU lines alone" $ do
      let ntu = markNotTakenUp (written "B" 50)
          signed = unwrap (signProRata today (order 100) [written "A" 50, ntu])
      signedOf signed `shouldBe` [Percent 50, Percent 0]
      lineStatus (signed !! 1) `shouldBe` StatusNotTakenUp

    it "gives the same answer when run twice" $ do
      let marketLines = [written "A" 30, written "B" 22.5, written "C" 22.5, written "D" 20, written "E" 17.5]
          once = unwrap (signProRata today (order 100) marketLines)
          twice = unwrap (signProRata today (order 100) once)
      signedOf twice `shouldBe` signedOf once

    it "signs nothing when there are no lines" $ do
      signProRata today (order 100) [] `shouldBe` Right []

    it "stays inside the rule: no signed share above written, total never above the order" $ do
      let marketLines = [written "A" 35, written "B" 33.3333, written "C" 27.5, written "D" 12.5]
      mapM_
        ( \points -> do
            let signed = unwrap (signProRata today (order points) marketLines)
            and [lineSigned line <= lineWritten line | line <- signed] `shouldBe` True
            (percentPoints (signedTotal signed) <= fromRational points) `shouldBe` True
        )
        [10, 33.3333, 50, 77.7777, 100]

  describe "clear" $ do
    it "removes every signed share and by-hand mark" $ do
      let lead = unwrap (signByHand today (shareOf 30) (written "A" 30))
          signed = unwrap (signProRata today (order 100) [lead, written "B" 50])
          cleared = clearAllSigned signed
      signedOf cleared `shouldBe` [Percent 0, Percent 0]
      map lineSignedByHand cleared `shouldBe` [False, False]

  describe "signed to order" $ do
    it "is clear when the signed total equals the order" $ do
      let signed = unwrap (signProRata today (order 100) [written "A" 60, written "B" 60])
      checkSignedToOrder today (order 100) signed `shouldBe` SignedToOrder

    it "says not signed to order before signing" $ do
      checkSignedToOrder today (order 100) [written "A" 60, written "B" 60]
        `shouldBe` NotSignedToOrder (Percent 0)

    it "says the order is above capacity, and how much is only indication" $ do
      let indication = unwrap (setFirmness IndicationOnly (written "B" 40))
      checkSignedToOrder today (order 100) [written "A" 50, indication]
        `shouldBe` OrderAboveCapacity (Percent 50) (Percent 40)

    it "is not blocked by 0.0001 of rounding" $ do
      let almost = [unwrap (signByHand today (shareOf 99.9999) (written "A" 100))]
      checkSignedToOrder today (order 100) almost `shouldBe` SignedToOrder

    it "does not change the order: the order stays what the broker typed" $ do
      -- The check reports; it has nowhere to write a new order.
      checkSignedToOrder today (order 100) [written "A" 40]
        `shouldBe` OrderAboveCapacity (Percent 40) (Percent 0)
