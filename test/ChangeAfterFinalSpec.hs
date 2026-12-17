{-# LANGUAGE OverloadedStrings #-}

-- | Tests for a change to a line after Final (spec 5.9).
--
-- The MRC used throughout is M01 on a Primary layer of 25,000,000 xs 0 with
-- an order of 100%:
--
-- > position 0: Alpha  written 60%  signed 60%
-- > position 1: Beta   written 40%  signed 40%
-- > position 2: Gamma  written 30%  not signed (a backup)
--
-- Today is 15 Dec 2026 and inception was 1 Dec 2026, so inception is in the
-- past. The grid is Final and the MRC has no Bound confirmation.
module ChangeAfterFinalSpec (spec) where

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

today :: Day
today = fromGregorian 2026 12 15

grid :: PermissionGrid
grid = defaultPermissions

broker, readOnly :: User
broker = testUser 1 "Briscoe" Broker
readOnly = testUser 5 "Sanders" ReadOnly

signedLine :: Text -> Rational -> Line
signedLine market share =
  let line = unwrap (mkLine market FollowLine (Percent (fromRational share)))
   in unwrap (setSignedShare False (Percent (fromRational share)) line)

writtenLine :: Text -> Rational -> Line
writtenLine market share = unwrap (mkLine market FollowLine (Percent (fromRational share)))

mrcLines :: [Line]
mrcLines = [signedLine "Alpha" 60, signedLine "Beta" 40, writtenLine "Gamma" 30]

finalContext :: ChangeContext
finalContext =
  ChangeContext
    { changeContextToday = today
    , changeContextInception = fromGregorian 2026 12 1
    , changeContextGridFinal = True
    , changeContextMrc =
        GridMrc
          { gridMrcId = MrcId "M01"
          , gridMrcLayer = unwrap (mkLayer Primary (Money 25000000) (Money 0))
          , gridMrcOrder = Just (Percent 100)
          , gridMrcLines = mrcLines
          }
    , changeContextBound = Nothing
    }

reason :: Text
reason = "Beta withdrew its line after the grid was marked Final"

change :: [LineChange] -> Either GateBlock ChangedMrc
change = changeLinesAfterFinal grid broker finalContext reason

statuses :: ChangedMrc -> [LineStatus]
statuses changed = map lineStatus (changedMrcLines changed)

spec :: Spec
spec = do
  describe "the warning before the save" $ do
    it "says the grid is Final and inception is in the past" $ do
      changeWarning finalContext `shouldBe` [GridMarkedFinal, InceptionInPast (fromGregorian 2026 12 1)]

    it "leaves out inception when it is still ahead" $ do
      changeWarning finalContext {changeContextInception = fromGregorian 2027 1 1} `shouldBe` [GridMarkedFinal]

  describe "replacing a carrier" $ do
    -- Beta (position 1) leaves; Delta takes its 40% and is signed 40%.
    let delta = signedLine "Delta" 40
        result = unwrap (change [ReplaceLine 1 delta])

    it "keeps the replaced line on record as Replaced, with no share" $ do
      map lineMarket (changedMrcLines result) `shouldBe` ["Alpha", "Beta", "Gamma", "Delta"]
      statuses result `shouldBe` [StatusSigned, StatusReplaced, StatusWritten, StatusSigned]
      map lineSigned (changedMrcLines result) `shouldBe` [Percent 60, Percent 0, Percent 0, Percent 40]

    it "adds the new carrier as a new line" $ do
      lineSigned (changedMrcLines result !! 3) `shouldBe` Percent 40

    it "logs the change with the user, date, reason and conditions" $ do
      let record = changedMrcRecord result
      lineChangeMrc record `shouldBe` MrcId "M01"
      lineChangeBy record `shouldBe` userId broker
      lineChangeOn record `shouldBe` today
      lineChangeReason record `shouldBe` reason
      lineChangeConditions record `shouldBe` [GridMarkedFinal, InceptionInPast (fromGregorian 2026 12 1)]
      lineChangeEntries record `shouldBe` [LineReplaced 1 3 today]

    it "flags the MRC as changed after Final" $ do
      changedMrcFlag result `shouldBe` ChangedAfterFinal (userId broker) today reason

    it "checks the MRC against its order again, and it is still signed to order" $ do
      changedMrcOrderCheck result `shouldBe` Just SignedToOrder

  describe "a change that leaves the MRC short of its order" $ do
    it "saves, and the check says what is now signed" $ do
      let result = unwrap (change [EditLine 0 (EditSigned (Percent 50))])
      changedMrcOrderCheck result `shouldBe` Just (NotSignedToOrder (Percent 90))
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineEdited 0]

    it "still carries the flag, which stays until the user puts it right" $ do
      let result = unwrap (change [ReplaceLine 1 (writtenLine "Delta" 40)])
      changedMrcOrderCheck result `shouldBe` Just (NotSignedToOrder (Percent 60))
      changedMrcFlag result `shouldBe` ChangedAfterFinal (userId broker) today reason

  describe "adding a line" $ do
    it "puts the new line at the end and logs it" $ do
      let result = unwrap (change [AddLine (writtenLine "Delta" 20)])
      map lineMarket (changedMrcLines result) `shouldBe` ["Alpha", "Beta", "Gamma", "Delta"]
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineAdded 3]

  describe "one dialog for the whole edit session" $ do
    it "applies every change in the session under one reason and one record" $ do
      let result = unwrap (change [EditLine 2 (EditWritten (Percent 25)), ReplaceLine 1 (signedLine "Delta" 40)])
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineEdited 2, LineReplaced 1 3 today]
      lineWritten (changedMrcLines result !! 2) `shouldBe` Percent 25

    it "saves nothing when one change in the session is refused" $ do
      change [ReplaceLine 1 (signedLine "Delta" 40), EditLine 0 (EditWritten (Percent 50))]
        `shouldBe` Left (LineChangeRefused 0 (WrittenBelowSigned (Percent 50) (Percent 60)))

  describe "the line rules still hold" $ do
    it "refuses a written share below the signed share" $ do
      change [EditLine 0 (EditWritten (Percent 50))]
        `shouldBe` Left (LineChangeRefused 0 (WrittenBelowSigned (Percent 50) (Percent 60)))

    it "refuses a signed share above the written share" $ do
      change [EditLine 0 (EditSigned (Percent 70))]
        `shouldBe` Left (LineChangeRefused 0 (SignedAboveWritten (Percent 70) (Percent 60)))

    it "refuses to replace a line that has already been replaced" $ do
      let once = unwrap (change [ReplaceLine 1 (signedLine "Delta" 40)])
      let contextAfter = finalContext {changeContextMrc = (changeContextMrc finalContext) {gridMrcLines = changedMrcLines once}}
      changeLinesAfterFinal grid broker contextAfter reason [ReplaceLine 1 (signedLine "Echo" 40)]
        `shouldBe` Left (LineChangeRefused 1 (LineIsNotActive StatusReplaced))

    it "refuses an edit to a line that does not exist" $ do
      change [EditLine 9 (EditWritten (Percent 10))] `shouldBe` Left (NoSuchLineOn (MrcId "M01") 9)

  describe "who may do it, and when" $ do
    it "needs Mark a grid Final" $ do
      changeLinesAfterFinal grid readOnly finalContext reason [AddLine (writtenLine "Delta" 20)]
        `shouldBe` Left (NotPermitted MarkGridFinal ReadOnly)

    it "records the reason without padding spaces" $ do
      let result = unwrap (changeLinesAfterFinal grid broker finalContext "  Beta withdrew  " [AddLine (writtenLine "Delta" 20)])
      lineChangeReason (changedMrcRecord result) `shouldBe` "Beta withdrew"
      changedFlagReason (changedMrcFlag result) `shouldBe` "Beta withdrew"

    it "does not let a quote past its valid-until date be signed by hand" $ do
      let lapsed = unwrap (setValidUntil (Just (fromGregorian 2026 12 1)) (writtenLine "Gamma" 30))
      let withLapsed = finalContext {changeContextMrc = (changeContextMrc finalContext) {gridMrcLines = [signedLine "Alpha" 60, signedLine "Beta" 40, lapsed]}}
      changeLinesAfterFinal grid broker withLapsed reason [EditLine 2 (EditSigned (Percent 30))]
        `shouldBe` Left (LineChangeRefused 2 (CannotSign (ValidityLapsed (fromGregorian 2026 12 1))))

    it "needs a reason" $ do
      changeLinesAfterFinal grid broker finalContext "" [AddLine (writtenLine "Delta" 20)] `shouldBe` Left ChangeNeedsReason
      changeLinesAfterFinal grid broker finalContext "   " [AddLine (writtenLine "Delta" 20)] `shouldBe` Left ChangeNeedsReason

    it "is only for a Final grid" $ do
      changeLinesAfterFinal grid broker finalContext {changeContextGridFinal = False} reason [AddLine (writtenLine "Delta" 20)]
        `shouldBe` Left GridNotFinal

    it "is not for an MRC with a Bound confirmation: that is an endorsement" $ do
      let bound = BoundConfirmation (userId broker) today PlatformPPL
      changeLinesAfterFinal grid broker finalContext {changeContextBound = Just bound} reason [AddLine (writtenLine "Delta" 20)]
        `shouldBe` Left (MrcBoundUseEndorsement (MrcId "M01"))

    it "refuses an empty session" $ do
      change [] `shouldBe` Left NothingToChange

  describe "what it leaves alone" $ do
    it "does not touch the lines it was not asked to change" $ do
      let result = unwrap (change [EditLine 2 (EditWritten (Percent 25))])
      take 2 (changedMrcLines result) `shouldBe` take 2 mrcLines
