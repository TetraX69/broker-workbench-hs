{-# LANGUAGE OverloadedStrings #-}

-- | Tests for an insurer's reply and an electronic decline on an API line
-- (spec 5.14.2, 5.14.3 point 4, 5.14.6 and 5.14.7).
--
-- The MRC for the after-Final tests (primary 25,000,000 xs 0, order 100%):
--
-- > position 0: Alpha  API line, firm, written 60%  signed 60%
-- > position 1: Beta   typed line, written 40%  signed 40%
-- > position 2: Gamma  API line, indication, written 30%  not signed
--
-- Today is 15 Dec 2026.
module InsurerReplySpec (spec) where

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

oldDate, newDate :: Day
oldDate = fromGregorian 2027 1 31
newDate = fromGregorian 2027 3 15

apiLine :: Text -> Rational -> Line
apiLine market share = unwrap (mkApiLine market FollowLine (Percent (fromRational share)) oldDate)

typedLine :: Text -> Rational -> Line
typedLine market share = unwrap (mkLine market FollowLine (Percent (fromRational share)))

signedTo :: Rational -> Line -> Line
signedTo share line = unwrap (setSignedShare False (Percent (fromRational share)) line)

handSigned :: Rational -> Line -> Line
handSigned share line = unwrap (setSignedShare True (Percent (fromRational share)) line)

reply :: Rational -> Firmness -> ApiInsurerReply
reply written firmness = ApiInsurerReply (Percent (fromRational written)) firmness newDate

resultOf :: ApiInsurerReply -> Line -> ReplyResult
resultOf insurerReply line = unwrap (applyApiInsurerReply insurerReply line)

spec :: Spec
spec = do
  describe "an insurer's reply on an API line" $ do
    let line = apiLine "Alpha" 60

    it "replaces the written share, firmness and valid-until date" $ do
      let updated = replyResultLine (resultOf (reply 45 IndicationOnly) line)
      lineWritten updated `shouldBe` Percent 45
      lineFirmness updated `shouldBe` IndicationOnly
      lineValidUntil updated `shouldBe` Just newDate

    it "has no effect on an unsigned line, so no re-check is needed" $ do
      let result = resultOf (reply 45 FirmLine) line
      replyResultEffects result `shouldBe` []
      replyNeedsSigningRecheck result `shouldBe` False

    it "has no effect when an unsigned line becomes an indication: there is nothing to clear" $ do
      let result = resultOf (reply 45 IndicationOnly) line
      replyResultEffects result `shouldBe` []
      replyNeedsSigningRecheck result `shouldBe` False

    it "keeps the market, role and channel" $ do
      let updated = replyResultLine (resultOf (reply 45 FirmLine) line)
      (lineMarket updated, lineRole updated, lineChannel updated) `shouldBe` ("Alpha", FollowLine, ChannelApi)

    it "refuses a typed line, in plain words" $ do
      applyApiInsurerReply (reply 45 FirmLine) (typedLine "Beta" 40) `shouldBe` Left NotAnApiLine
      explain (LineProblem NotAnApiLine) `shouldSatisfy` T.isInfixOf "typed in"

    it "refuses a written share of nil, or above 100%" $ do
      applyApiInsurerReply (reply 0 FirmLine) line `shouldBe` Left (WrittenMustBeMoreThanZero (Percent 0))
      case applyApiInsurerReply (reply 100.01 FirmLine) line of
        Left (ShareOutOfRange _) -> pure ()
        other -> expectationFailure ("expected ShareOutOfRange, got " ++ show other)

    it "accepts 100% and just above nil" $ do
      fmap (lineWritten . replyResultLine) (applyApiInsurerReply (reply 100 FirmLine) line) `shouldBe` Right (Percent 100)
      fmap (lineWritten . replyResultLine) (applyApiInsurerReply (reply 0.01 FirmLine) line) `shouldBe` Right (Percent 0.01)

    it "refuses a line that is not active" $ do
      applyApiInsurerReply (reply 45 FirmLine) (markNotTakenUp line) `shouldBe` Left (LineIsNotActive StatusNotTakenUp)
      applyApiInsurerReply (reply 45 FirmLine) (markReplaced line) `shouldBe` Left (LineIsNotActive StatusReplaced)
      let declined = unwrap (recordApiDecline Nothing line)
      applyApiInsurerReply (reply 45 FirmLine) declined `shouldBe` Left (LineIsNotActive StatusDeclined)
      let bound = unwrap (markBound (signedTo 60 line))
      applyApiInsurerReply (reply 45 FirmLine) bound `shouldBe` Left (LineIsNotActive StatusBound)

    it "lets the broker's lock stand afterwards: a new date still comes only from the insurer" $ do
      let updated = replyResultLine (resultOf (reply 45 FirmLine) line)
      setValidUntil (Just oldDate) updated `shouldBe` Left (ApiTermsLocked LockedValidUntil)

    it "makes a lapsed quote one that cannot be signed" $ do
      let lapsed = ApiInsurerReply (Percent 60) FirmLine (fromGregorian 2026 12 1)
          updated = replyResultLine (resultOf lapsed line)
      noSignReason today updated `shouldBe` Just (ValidityLapsed (fromGregorian 2026 12 1))

  describe "an insurer's reply on a signed API line" $ do
    let signed' = signedTo 60 (apiLine "Alpha" 60)

    it "caps the signed share when the insurer now writes less" $ do
      let result = resultOf (reply 50 FirmLine) signed'
          updated = replyResultLine result
      lineSigned updated `shouldBe` Percent 50
      lineWritten updated `shouldBe` Percent 50
      lineStatus updated `shouldBe` StatusSigned
      replyResultEffects result `shouldBe` [SignedShareCapped (Percent 60) (Percent 50)]
      replyNeedsSigningRecheck result `shouldBe` True

    it "caps at the new written share, not below it, for a small cut" $ do
      let result = resultOf (reply 59.99 FirmLine) signed'
      lineSigned (replyResultLine result) `shouldBe` Percent 59.99

    it "leaves the signed share alone when written equals signed" $ do
      let result = resultOf (reply 60 FirmLine) signed'
      lineSigned (replyResultLine result) `shouldBe` Percent 60
      replyResultEffects result `shouldBe` []

    it "leaves the signed share alone when the insurer writes more" $ do
      let result = resultOf (reply 70 FirmLine) signed'
      lineSigned (replyResultLine result) `shouldBe` Percent 60
      lineWritten (replyResultLine result) `shouldBe` Percent 70
      replyNeedsSigningRecheck result `shouldBe` False

    it "clears the signed share when the reply makes the line an indication" $ do
      let result = resultOf (reply 60 IndicationOnly) signed'
          updated = replyResultLine result
      lineSigned updated `shouldBe` Percent 0
      lineStatus updated `shouldBe` StatusWritten
      lineFirmness updated `shouldBe` IndicationOnly
      replyResultEffects result `shouldBe` [SignedShareCleared (Percent 60)]
      replyNeedsSigningRecheck result `shouldBe` True

    it "reports an indication that also writes less as one clearing, not two effects" $ do
      let result = resultOf (reply 40 IndicationOnly) signed'
      replyResultEffects result `shouldBe` [SignedShareCleared (Percent 60)]
      lineSigned (replyResultLine result) `shouldBe` Percent 0

    it "never leaves the signed share above the written share" $ do
      mapM_
        ( \(written, firmness) ->
            let updated = replyResultLine (resultOf (reply written firmness) signed')
             in lineSigned updated <= lineWritten updated `shouldBe` True
        )
        [(10, FirmLine), (59.99, FirmLine), (60, FirmLine), (80, FirmLine), (10, IndicationOnly), (100, IndicationOnly)]

    it "keeps the typed-by-hand mark on a share that is only capped" $ do
      let byHand = handSigned 60 (apiLine "Alpha" 60)
          updated = replyResultLine (resultOf (reply 50 FirmLine) byHand)
      lineSignedByHand updated `shouldBe` True

    it "drops the by-hand mark when the signed share is cleared" $ do
      let byHand = handSigned 60 (apiLine "Alpha" 60)
          updated = replyResultLine (resultOf (reply 60 IndicationOnly) byHand)
      lineSignedByHand updated `shouldBe` False

    it "stops an indication counting as capacity at once" $ do
      let updated = replyResultLine (resultOf (reply 60 IndicationOnly) signed')
      capacitySecured today [updated, typedLine "Beta" 40] `shouldBe` Percent 40

  describe "an insurer's reply that makes an indication firm" $ do
    it "drops the broker's earlier confirmation note" $ do
      let indication = unwrap (setFirmness IndicationOnly (apiLine "Gamma" 30))
          confirmed = unwrap (confirmFirm "Email from the underwriter" indication)
          again = unwrap (setFirmness IndicationOnly confirmed)
          updated = replyResultLine (resultOf (reply 30 FirmLine) again)
      lineFirmness updated `shouldBe` FirmLine
      lineFirmConfirmation updated `shouldBe` Nothing

    it "needs no note from the broker: it is the insurer's own word" $ do
      let indication = unwrap (setFirmness IndicationOnly (apiLine "Gamma" 30))
      fmap (lineFirmness . replyResultLine) (applyApiInsurerReply (reply 30 FirmLine) indication) `shouldBe` Right FirmLine

  describe "an insurer's electronic decline" $ do
    let signed' = signedTo 60 (apiLine "Alpha" 60)

    it "marks the line Declined, with the reason, and clears the signed share" $ do
      let declined = unwrap (recordApiDecline (Just "Outside appetite for this occupancy") signed')
      lineStatus declined `shouldBe` StatusDeclined
      lineSigned declined `shouldBe` Percent 0
      lineSignedByHand (unwrap (recordApiDecline Nothing (handSigned 60 (apiLine "Alpha" 60)))) `shouldBe` False
      lineDeclineReason declined `shouldBe` Just "Outside appetite for this occupancy"

    it "keeps the written share and the channel on record" $ do
      let declined = unwrap (recordApiDecline Nothing signed')
      lineWritten declined `shouldBe` Percent 60
      lineChannel declined `shouldBe` ChannelApi

    it "trims the reason, and treats a blank or missing reason as none" $ do
      lineDeclineReason (unwrap (recordApiDecline (Just "  No capacity  ") signed')) `shouldBe` Just "No capacity"
      lineDeclineReason (unwrap (recordApiDecline (Just "   ") signed')) `shouldBe` Nothing
      lineDeclineReason (unwrap (recordApiDecline Nothing signed')) `shouldBe` Nothing

    it "takes the line out of the capacity secured and the signed total at once" $ do
      let declined = unwrap (recordApiDecline Nothing signed')
          others = [typedLine "Beta" 40]
      capacitySecured today (signed' : others) `shouldBe` Percent 100
      capacitySecured today (declined : others) `shouldBe` Percent 40
      signedTotal (declined : others) `shouldBe` Percent 0
      writtenTotal (declined : others) `shouldBe` Percent 40

    it "declines an unsigned line, an indication and an NTU line too" $ do
      fmap lineStatus (recordApiDecline Nothing (apiLine "Alpha" 60)) `shouldBe` Right StatusDeclined
      fmap lineStatus (recordApiDecline Nothing (unwrap (setFirmness IndicationOnly (apiLine "Gamma" 30)))) `shouldBe` Right StatusDeclined
      fmap lineStatus (recordApiDecline Nothing (markNotTakenUp signed')) `shouldBe` Right StatusDeclined

    it "refuses a line that is already Bound, Replaced or Declined" $ do
      let bound = unwrap (markBound signed')
          declined = unwrap (recordApiDecline Nothing signed')
      recordApiDecline Nothing bound `shouldBe` Left (CannotDecline StatusBound)
      recordApiDecline Nothing (markReplaced signed') `shouldBe` Left (CannotDecline StatusReplaced)
      recordApiDecline Nothing declined `shouldBe` Left (CannotDecline StatusDeclined)

    it "refuses a typed line" $ do
      recordApiDecline Nothing (typedLine "Beta" 40) `shouldBe` Left NotAnApiLine

    it "says why in plain words" $ do
      explain (LineProblem (CannotDecline StatusBound)) `shouldSatisfy` T.isInfixOf "bound"
      explain (LineProblem (CannotDecline StatusReplaced)) `shouldSatisfy` T.isInfixOf "replaced"
      explain (LineProblem (CannotDecline StatusDeclined)) `shouldSatisfy` T.isInfixOf "declined"

  describe "binding a line" $ do
    it "binds a signed line, and only a signed line" $ do
      fmap lineStatus (markBound (signedTo 60 (apiLine "Alpha" 60))) `shouldBe` Right StatusBound
      markBound (apiLine "Alpha" 60) `shouldBe` Left (LineIsNotActive StatusWritten)

  describe "a reply or decline after Final (spec 5.9)" $ do
    let broker = testUser 1 "Briscoe" Broker
        grid = defaultPermissions
        why = "Insurer replied after the grid was marked Final" :: Text
        mrcLines = [signedTo 60 (apiLine "Alpha" 60), signedTo 40 (typedLine "Beta" 40), unwrap (setFirmness IndicationOnly (apiLine "Gamma" 30))]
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
        change = changeLinesAfterFinal grid broker finalContext why

    it "applies a reply, logs what it did to the signed share, and checks the order again" $ do
      let result = unwrap (change [InsurerReply 0 (reply 50 FirmLine)])
      map lineSigned (changedMrcLines result) `shouldBe` [Percent 50, Percent 40, Percent 0]
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineReplyApplied 0 [SignedShareCapped (Percent 60) (Percent 50)]]
      changedMrcOrderCheck result `shouldSatisfy` (/= Just SignedToOrder)

    it "clears the signed share when the reply makes the line an indication" $ do
      let result = unwrap (change [InsurerReply 0 (reply 60 IndicationOnly)])
      map lineSigned (changedMrcLines result) `shouldBe` [Percent 0, Percent 40, Percent 0]
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineReplyApplied 0 [SignedShareCleared (Percent 60)]]
      changedMrcOrderCheck result `shouldSatisfy` (/= Just SignedToOrder)

    it "logs a reply that changes no signed share with no effects, and the MRC stays signed to order" $ do
      let result = unwrap (change [InsurerReply 0 (reply 70 FirmLine)])
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineReplyApplied 0 []]
      changedMrcOrderCheck result `shouldBe` Just SignedToOrder

    it "refuses a reply on the typed line, naming its position" $ do
      case change [InsurerReply 1 (reply 50 FirmLine)] of
        Left block -> block `shouldBe` LineChangeRefused 1 NotAnApiLine
        Right _ -> expectationFailure "the reply should have been refused"

    it "records a decline, and the MRC is no longer signed to order" $ do
      let result = unwrap (change [InsurerDecline 0 (Just "Outside appetite")])
      map lineStatus (changedMrcLines result) `shouldBe` [StatusDeclined, StatusSigned, StatusWritten]
      lineDeclineReason (head' (changedMrcLines result)) `shouldBe` Just "Outside appetite"
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineDeclinedByInsurer 0]
      changedMrcOrderCheck result `shouldSatisfy` (/= Just SignedToOrder)

    it "refuses a decline of the typed line" $ do
      case change [InsurerDecline 1 Nothing] of
        Left block -> block `shouldBe` LineChangeRefused 1 NotAnApiLine
        Right _ -> expectationFailure "the decline should have been refused"

    it "refuses a second decline of the same line in one session" $ do
      case change [InsurerDecline 0 Nothing, InsurerDecline 0 Nothing] of
        Left block -> block `shouldBe` LineChangeRefused 0 (CannotDecline StatusDeclined)
        Right _ -> expectationFailure "the second decline should have been refused"

    it "lets a declined line's place be taken by a typed line for the same market" $ do
      let result = unwrap (change [InsurerDecline 2 (Just "No appetite"), AddLine (typedLine "Gamma" 30)])
      map lineStatus (changedMrcLines result) `shouldBe` [StatusSigned, StatusSigned, StatusDeclined, StatusWritten]
      lineChangeEntries (changedMrcRecord result) `shouldBe` [LineDeclinedByInsurer 2, LineAdded 3]

  where
    head' :: [Line] -> Line
    head' marketLines = case marketLines of
      (first' : _) -> first'
      [] -> error "no lines"
