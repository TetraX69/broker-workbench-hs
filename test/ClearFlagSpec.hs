{-# LANGUAGE OverloadedStrings #-}

-- | Tests for clearing the "Changed after Final" flag.
--
-- The MRC is M01 with an order of 100%: Alpha signed 60%, Beta signed 40%.
-- Briscoe (Broker) made the change; Palmer (Account Executive) reviews it.
module ClearFlagSpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Test.Hspec
import TestHelpers (testUser, unwrap)
import Workbench.Gates
import Workbench.Identifiers (MrcId (..))
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Permissions
import Workbench.Signing

changeDay, clearDay :: Day
changeDay = fromGregorian 2026 12 15
clearDay = fromGregorian 2026 12 16

grid :: PermissionGrid
grid = defaultPermissions

broker, executive, readOnly :: User
broker = testUser 1 "Briscoe" Broker
executive = testUser 2 "Palmer" AccountExecutive
readOnly = testUser 5 "Sanders" ReadOnly

signedLine :: Text -> Rational -> Line
signedLine market share =
  let line = unwrap (mkLine market FollowLine (Percent (fromRational share)))
   in unwrap (setSignedShare False (Percent (fromRational share)) line)

mrcWith :: Maybe Percent -> [Line] -> GridMrc
mrcWith order marketLines =
  GridMrc
    { gridMrcId = MrcId "M01"
    , gridMrcLayer = unwrap (mkLayer Primary (Money 25000000) (Money 0))
    , gridMrcOrder = order
    , gridMrcLines = marketLines
    }

goodMrc :: GridMrc
goodMrc = mrcWith (Just (Percent 100)) [signedLine "Alpha" 60, signedLine "Beta" 40]

flag :: ChangedAfterFinal
flag = ChangedAfterFinal (userId broker) changeDay "Beta replaced Delta after Final"

note :: Text
note = "Checked the slip: Beta's 40% is signed and the order is met"

clearBy :: User -> GridMrc -> Text -> Either GateBlock ClearedMrc
clearBy user mrc = clearChangedAfterFinalFlag grid user clearDay mrc flag

spec :: Spec
spec = do
  describe "clearing the flag" $ do
    let cleared = unwrap (clearBy executive goodMrc note)
        record = clearedMrcRecord cleared

    it "leaves the MRC with no flag" $ do
      clearedMrcFlag cleared `shouldBe` Nothing

    it "records who cleared it, when, and the review note" $ do
      flagClearanceMrc record `shouldBe` MrcId "M01"
      flagClearedBy record `shouldBe` userId executive
      flagClearedOn record `shouldBe` clearDay
      flagClearanceNote record `shouldBe` note

    it "keeps the flag that was cleared on the record" $ do
      flagClearedFlag record `shouldBe` flag

    it "trims the note" $ do
      flagClearanceNote (clearedMrcRecord (unwrap (clearBy executive goodMrc "  looks right \n"))) `shouldBe` "looks right"

    it "clears an MRC that has no order, as there is nothing to sign to" $ do
      clearBy executive (mrcWith Nothing [signedLine "Alpha" 30]) note `shouldSatisfy` isRight'

  describe "who may clear it" $ do
    it "refuses the user who made the change, even with permission" $ do
      clearBy broker goodMrc note `shouldBe` Left (CannotClearOwnChange (userId broker))

    it "lets a second qualified user clear it" $ do
      clearBy executive goodMrc note `shouldSatisfy` isRight'

    it "refuses a user without Mark a grid Final" $ do
      clearBy readOnly goodMrc note `shouldBe` Left (NotPermitted MarkGridFinal ReadOnly)

    it "refuses an inactive user" $ do
      clearBy (executive {userIsActive = False}) goodMrc note `shouldBe` Left UserNotActive

  describe "the review note" $ do
    it "is required" $ do
      clearBy executive goodMrc "" `shouldBe` Left ClearNeedsReviewNote

    it "must be more than spaces" $ do
      clearBy executive goodMrc "  \n " `shouldBe` Left ClearNeedsReviewNote

  describe "an MRC that is not signed to its order" $ do
    it "keeps the flag when there is not enough capacity for the order" $ do
      let short = mrcWith (Just (Percent 100)) [signedLine "Alpha" 60, signedLine "Beta" 30]
      clearBy executive short note
        `shouldBe` Left (ClearBlockedNotSignedToOrder (MrcId "M01") (OrderAboveCapacity (Percent 90) (Percent 0)))

    it "keeps the flag when the signed total is short but a backup line is written" $ do
      let backup = unwrap (mkLine "Gamma" FollowLine (Percent 30))
          short = mrcWith (Just (Percent 100)) [signedLine "Alpha" 60, signedLine "Beta" 30, backup]
      clearBy executive short note
        `shouldBe` Left (ClearBlockedNotSignedToOrder (MrcId "M01") (NotSignedToOrder (Percent 90)))

    it "keeps the flag when the signed total is over" $ do
      let over = mrcWith (Just (Percent 100)) [signedLine "Alpha" 60, signedLine "Beta" 50]
      clearBy executive over note
        `shouldBe` Left (ClearBlockedNotSignedToOrder (MrcId "M01") (NotSignedToOrder (Percent 110)))

    it "clears once the lines are put right" $ do
      let fixed = mrcWith (Just (Percent 100)) [signedLine "Alpha" 60, signedLine "Beta" 30, signedLine "Gamma" 10]
      clearBy executive fixed note `shouldSatisfy` isRight'

  describe "which refusal comes first" $ do
    it "checks permission before anything else" $ do
      let short = mrcWith (Just (Percent 100)) [signedLine "Alpha" 10]
      clearChangedAfterFinalFlag grid readOnly clearDay short (flag {changedFlagBy = userId readOnly}) ""
        `shouldBe` Left (NotPermitted MarkGridFinal ReadOnly)

    it "asks for the note before checking who made the change" $ do
      clearBy broker goodMrc "" `shouldBe` Left ClearNeedsReviewNote

    it "checks who made the change before checking the signing" $ do
      let short = mrcWith (Just (Percent 100)) [signedLine "Alpha" 10]
      clearBy broker short note `shouldBe` Left (CannotClearOwnChange (userId broker))

isRight' :: Either a b -> Bool
isRight' result = case result of
  Right _ -> True
  Left _ -> False
