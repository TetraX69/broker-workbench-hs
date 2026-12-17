{-# LANGUAGE OverloadedStrings #-}

-- | Tests for API-channel lines (spec 5.14.3, 5.14.5, 5.5.5 point 4 and 5.9
-- point 11): the insurer's terms are locked, and the broker can change the
-- status and sign the line.
--
-- The MRC for the after-Final tests (primary 25,000,000 xs 0, order 100%):
--
-- > position 0: Alpha  API line, firm, written 60%  signed 60%  valid until 31 Jan 2027
-- > position 1: Beta   typed line, written 40%  signed 40%
-- > position 2: Gamma  API line, indication, written 30%  not signed
--
-- Today is 15 Dec 2026.
module ApiLinesSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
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
import Workbench.Validation

today :: Day
today = fromGregorian 2026 12 15

validUntil :: Day
validUntil = fromGregorian 2027 1 31

apiLine :: Text -> Rational -> Line
apiLine market share = unwrap (mkApiLine market FollowLine (Percent (fromRational share)) validUntil)

typedLine :: Text -> Rational -> Line
typedLine market share = unwrap (mkLine market FollowLine (Percent (fromRational share)))

signedTo :: Rational -> Line -> Line
signedTo share line = unwrap (setSignedShare False (Percent (fromRational share)) line)

apiIndication :: Text -> Rational -> Line
apiIndication market share = unwrap (setFirmness IndicationOnly (apiLine market share))

isLeft' :: Either a b -> Bool
isLeft' result = case result of
  Left _ -> True
  Right _ -> False

spec :: Spec
spec = do
  describe "building lines" $ do
    it "makes a typed line by default, with no confirmation note" $ do
      let line = typedLine "Alpha" 60
      lineChannel line `shouldBe` ChannelTyped
      lineFirmConfirmation line `shouldBe` Nothing

    it "makes an API line firm, with its valid-until date" $ do
      let line = apiLine "Alpha" 60
      lineChannel line `shouldBe` ChannelApi
      lineFirmness line `shouldBe` FirmLine
      lineValidUntil line `shouldBe` Just validUntil
      lineWritten line `shouldBe` Percent 60

    it "applies the usual line rules to an API line" $ do
      mkApiLine "  " LeadLine (Percent 50) validUntil `shouldBe` Left MarketNameMissing
      mkApiLine "Alpha" LeadLine (Percent 0) validUntil `shouldBe` Left (WrittenMustBeMoreThanZero (Percent 0))

  describe "the insurer's terms on an API line are locked" $ do
    let line = apiLine "Alpha" 60

    it "refuses a new written share, even a valid one" $ do
      setWritten (Percent 50) line `shouldBe` Left (ApiTermsLocked LockedWritten)

    it "refuses a new valid-until date, or clearing it" $ do
      setValidUntil (Just (fromGregorian 2027 6 1)) line `shouldBe` Left (ApiTermsLocked LockedValidUntil)
      setValidUntil Nothing line `shouldBe` Left (ApiTermsLocked LockedValidUntil)

    it "refuses a change to each term the line or its MRC holds" $ do
      mapM_
        (\term -> refuseApiTermChange term line `shouldBe` Left (ApiTermsLocked term))
        [LockedWritten, LockedRole, LockedBrokerage, LockedPremium, LockedValidUntil]

    it "lets a typed line change all of them" $ do
      let typed = typedLine "Beta" 40
      fmap lineWritten (setWritten (Percent 50) typed) `shouldBe` Right (Percent 50)
      fmap lineValidUntil (setValidUntil (Just validUntil) typed) `shouldBe` Right (Just validUntil)
      mapM_
        (\term -> refuseApiTermChange term typed `shouldBe` Right ())
        [LockedWritten, LockedRole, LockedBrokerage, LockedPremium, LockedValidUntil]

    it "says why, in plain words, naming the term" $ do
      explain (LineProblem (ApiTermsLocked LockedWritten)) `shouldSatisfy` T.isInfixOf "written share"
      explain (LineProblem (ApiTermsLocked LockedWritten)) `shouldSatisfy` T.isInfixOf "locked"
      explain (LineProblem (ApiTermsLocked LockedBrokerage)) `shouldSatisfy` T.isInfixOf "brokerage"
      explain (LineProblem (ApiTermsLocked LockedPremium)) `shouldSatisfy` T.isInfixOf "premium"
      explain (LineProblem (ApiTermsLocked LockedRole)) `shouldSatisfy` T.isInfixOf "role"
      explain (LineProblem (ApiTermsLocked LockedValidUntil)) `shouldSatisfy` T.isInfixOf "valid-until"

  describe "what the broker can still do to an API line" $ do
    let line = apiLine "Alpha" 60

    it "signs it up to the written share" $ do
      fmap lineSigned (setSignedShare True (Percent 60) line) `shouldBe` Right (Percent 60)
      fmap lineSigned (setSignedShare True (Percent 25) line) `shouldBe` Right (Percent 25)

    it "refuses a signed share above the written share" $ do
      setSignedShare True (Percent 60.01) line `shouldBe` Left (SignedAboveWritten (Percent 60.01) (Percent 60))

    it "refuses to sign it once its valid-until date has passed" $ do
      signByHand (fromGregorian 2027 2 1) (Percent 30) line `shouldBe` Left (CannotSign (ValidityLapsed validUntil))
      fmap lineSigned (signByHand validUntil (Percent 30) line) `shouldBe` Right (Percent 30)

    it "moves it between firm and indication while unsigned" $ do
      fmap lineFirmness (setFirmness IndicationOnly line) `shouldBe` Right IndicationOnly

    it "refuses to make a signed API line an indication" $ do
      let signed' = signedTo 60 line
      setFirmness IndicationOnly signed' `shouldBe` Left IndicationCannotBeSigned

    it "marks it not taken up, and clears its signed share" $ do
      let ntu = markNotTakenUp (signedTo 60 line)
      lineStatus ntu `shouldBe` StatusNotTakenUp
      lineSigned ntu `shouldBe` Percent 0

    it "can be replaced by another carrier" $ do
      lineStatus (markReplaced (signedTo 60 line)) `shouldBe` StatusReplaced

    it "keeps the channel through every status change" $ do
      lineChannel (markNotTakenUp line) `shouldBe` ChannelApi
      lineChannel (markReplaced line) `shouldBe` ChannelApi
      lineChannel (signedTo 60 line) `shouldBe` ChannelApi
      fmap lineChannel (setFirmness IndicationOnly line) `shouldBe` Right ChannelApi

  describe "indication back to firm" $ do
    let indication = apiIndication "Gamma" 30

    it "is refused on an API line by the plain status change" $ do
      setFirmness FirmLine indication `shouldBe` Left ApiFirmNeedsConfirmation

    it "is not in the way when an API line is already firm" $ do
      fmap lineFirmness (setFirmness FirmLine (apiLine "Alpha" 60)) `shouldBe` Right FirmLine

    it "is refused without a note, or with a blank note" $ do
      confirmFirm "" indication `shouldBe` Left FirmConfirmationNeedsNote
      confirmFirm "   " indication `shouldBe` Left FirmConfirmationNeedsNote

    it "goes through with a note, which is kept without the spaces around it" $ do
      let firm = unwrap (confirmFirm "  Email from the underwriter, 3 Dec  " indication)
      lineFirmness firm `shouldBe` FirmLine
      lineFirmConfirmation firm `shouldBe` Just "Email from the underwriter, 3 Dec"

    it "leaves the terms locked afterwards" $ do
      let firm = unwrap (confirmFirm "Email from the underwriter" indication)
      setWritten (Percent 20) firm `shouldBe` Left (ApiTermsLocked LockedWritten)
      lineChannel firm `shouldBe` ChannelApi

    it "can then be signed" $ do
      let firm = unwrap (confirmFirm "Email from the underwriter" indication)
      fmap lineSigned (setSignedShare False (Percent 30) firm) `shouldBe` Right (Percent 30)

    it "is refused on a line that is already firm" $ do
      confirmFirm "Email" (apiLine "Alpha" 60) `shouldBe` Left LineIsAlreadyFirm

    it "moves freely on a typed line, with no note" $ do
      let typedIndication = unwrap (setFirmness IndicationOnly (typedLine "Beta" 40))
      fmap lineFirmness (setFirmness FirmLine typedIndication) `shouldBe` Right FirmLine
      fmap lineFirmConfirmation (setFirmness FirmLine typedIndication) `shouldBe` Right Nothing

    it "still takes a note on a typed line if one is given" $ do
      let typedIndication = unwrap (setFirmness IndicationOnly (typedLine "Beta" 40))
      fmap lineFirmConfirmation (confirmFirm "Phone call" typedIndication) `shouldBe` Right (Just "Phone call")

    it "says what is needed, in plain words" $ do
      explain (LineProblem ApiFirmNeedsConfirmation) `shouldSatisfy` T.isInfixOf "note"
      explain (LineProblem FirmConfirmationNeedsNote) `shouldSatisfy` T.isInfixOf "note"
      explain (LineProblem LineIsAlreadyFirm) `shouldSatisfy` T.isInfixOf "already firm"

  describe "a change after Final (spec 5.9)" $ do
    let broker = testUser 1 "Briscoe" Broker
        grid = defaultPermissions
        reason = "Carrier changes after the grid was marked Final" :: Text
        mrcLines = [signedTo 60 (apiLine "Alpha" 60), signedTo 40 (typedLine "Beta" 40), apiIndication "Gamma" 30]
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
        change = changeLinesAfterFinal grid broker finalContext reason

    it "refuses a new written share on an API line, naming its position" $ do
      isLeft' (change [EditLine 0 (EditWritten (Percent 50))]) `shouldBe` True
      either (explain . GateProblem) (const "") (change [EditLine 0 (EditWritten (Percent 50))])
        `shouldSatisfy` T.isInfixOf "locked"

    it "names the line and the locked term in the refusal" $ do
      case change [EditLine 0 (EditWritten (Percent 50))] of
        Left block -> block `shouldBe` LineChangeRefused 0 (ApiTermsLocked LockedWritten)
        Right _ -> expectationFailure "the edit should have been refused"

    it "refuses a new valid-until date on an API line" $ do
      case change [EditLine 0 (EditValidUntil (Just (fromGregorian 2027 6 1)))] of
        Left block -> block `shouldBe` LineChangeRefused 0 (ApiTermsLocked LockedValidUntil)
        Right _ -> expectationFailure "the edit should have been refused"

    it "lets the same edits through on the typed line" $ do
      let result = unwrap (change [EditLine 1 (EditWritten (Percent 45)), EditLine 1 (EditValidUntil (Just validUntil))])
      map lineWritten (changedMrcLines result) `shouldBe` [Percent 60, Percent 45, Percent 30]
      lineValidUntil (changedMrcLines result !! 1) `shouldBe` Just validUntil

    it "refuses the whole session when one change breaks the lock" $ do
      isLeft' (change [EditLine 1 (EditWritten (Percent 45)), EditLine 0 (EditWritten (Percent 50))]) `shouldBe` True

    it "lets the broker sign an API line by hand, up to its written share" $ do
      let result = unwrap (change [EditLine 0 (EditSigned (Percent 50))])
      map lineSigned (changedMrcLines result) `shouldBe` [Percent 50, Percent 40, Percent 0]
      changedMrcOrderCheck result `shouldBe` Just (NotSignedToOrder (Percent 90))

    it "refuses a signed share above the written share on an API line" $ do
      case change [EditLine 0 (EditSigned (Percent 65))] of
        Left block -> block `shouldBe` LineChangeRefused 0 (SignedAboveWritten (Percent 65) (Percent 60))
        Right _ -> expectationFailure "the edit should have been refused"

    it "lets the broker mark an API line not taken up" $ do
      let result = unwrap (change [EditLine 0 MarkNotTakenUp])
      map lineStatus (changedMrcLines result) `shouldBe` [StatusNotTakenUp, StatusSigned, StatusWritten]
      lineSigned (head' (changedMrcLines result)) `shouldBe` Percent 0
      -- Alpha's 60% has gone, so the MRC is no longer signed to order.
      changedMrcOrderCheck result `shouldSatisfy` (/= Just SignedToOrder)

    it "refuses to mark a line not taken up twice" $ do
      case change [EditLine 0 MarkNotTakenUp, EditLine 0 MarkNotTakenUp] of
        Left block -> block `shouldBe` LineChangeRefused 0 (LineIsNotActive StatusNotTakenUp)
        Right _ -> expectationFailure "the second edit should have been refused"

    it "moves an unsigned API line to an indication in the same session" $ do
      let result = unwrap (change [EditLine 0 (EditSigned (Percent 0)), EditLine 0 (EditFirmness IndicationOnly)])
      lineFirmness (head' (changedMrcLines result)) `shouldBe` IndicationOnly

    it "refuses an API indication going back to firm without a note" $ do
      case change [EditLine 2 (EditFirmness FirmLine)] of
        Left block -> block `shouldBe` LineChangeRefused 2 ApiFirmNeedsConfirmation
        Right _ -> expectationFailure "the edit should have been refused"
      case change [EditLine 2 (ConfirmFirm "  ")] of
        Left block -> block `shouldBe` LineChangeRefused 2 FirmConfirmationNeedsNote
        Right _ -> expectationFailure "the edit should have been refused"

    it "takes an API indication back to firm with a note" $ do
      let result = unwrap (change [EditLine 2 (ConfirmFirm "Email from the underwriter")])
          gamma = changedMrcLines result !! 2
      lineFirmness gamma `shouldBe` FirmLine
      lineFirmConfirmation gamma `shouldBe` Just "Email from the underwriter"
      lineChannel gamma `shouldBe` ChannelApi

    it "moves a typed line between firm and indication freely" $ do
      let toIndication = unwrap (change [EditLine 1 (EditSigned (Percent 0)), EditLine 1 (EditFirmness IndicationOnly)])
          back = unwrap (changeLinesAfterFinal grid broker finalContext {changeContextMrc = (changeContextMrc finalContext) {gridMrcLines = changedMrcLines toIndication}} reason [EditLine 1 (EditFirmness FirmLine)])
      lineFirmness (changedMrcLines toIndication !! 1) `shouldBe` IndicationOnly
      lineFirmness (changedMrcLines back !! 1) `shouldBe` FirmLine

    it "lets an API line be replaced by a new carrier, and logs it" $ do
      let delta = signedTo 60 (typedLine "Delta" 60)
          result = unwrap (change [ReplaceLine 0 delta])
      map lineStatus (changedMrcLines result) `shouldBe` [StatusReplaced, StatusSigned, StatusWritten, StatusSigned]
      lineChannel (head' (changedMrcLines result)) `shouldBe` ChannelApi
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineReplaced 0 3 today]
      changedMrcOrderCheck result `shouldBe` Just SignedToOrder

    it "lets an API line be replaced by a new API line" $ do
      let delta = signedTo 60 (apiLine "Delta" 60)
          result = unwrap (change [ReplaceLine 0 delta])
      lineChannel (changedMrcLines result !! 3) `shouldBe` ChannelApi
      lineSigned (changedMrcLines result !! 3) `shouldBe` Percent 60

    it "refuses to replace an API line that is no longer active" $ do
      case change [EditLine 0 MarkNotTakenUp, ReplaceLine 0 (apiLine "Delta" 60)] of
        Left block -> block `shouldBe` LineChangeRefused 0 (LineIsNotActive StatusNotTakenUp)
        Right _ -> expectationFailure "the replacement should have been refused"

  where
    head' :: [Line] -> Line
    head' marketLines = case marketLines of
      (first' : _) -> first'
      [] -> error "no lines"
