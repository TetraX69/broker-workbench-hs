{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the gates: stage moves, Mark grid Final, peer review, MRC
-- creation and Bound confirmation.
module GatesSpec (spec) where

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
import Workbench.Sanctions

today :: Day
today = fromGregorian 2026 12 15

grid :: PermissionGrid
grid = defaultPermissions

broker, executive, manager, readOnly :: User
broker = testUser 1 "Briscoe" Broker
executive = testUser 2 "Palmer" AccountExecutive
manager = testUser 3 "Quinn" AccountManager
readOnly = testUser 5 "Sanders" ReadOnly

-- | A placement that is ready to move through every stage.
facts :: PlacementFacts
facts =
  PlacementFacts
    { factsScreening = NoMatch
    , factsLayerCount = 1
    , factsWrittenLineCount = 1
    , factsGridFinal = False
    , factsBoundConfirmations = 0
    }

-- | A decision, for building cleared and confirmed statuses.
someDecision :: Decision
someDecision = Decision (UserId 4) today "reason"

-- | $25m xs $25m.
upperLayer :: Layer
upperLayer = unwrap (mkLayer ExcessOfLoss (Money 25000000) (Money 25000000))

-- | $25m xs $50m: a different layer group.
topLayer :: Layer
topLayer = unwrap (mkLayer ExcessOfLoss (Money 25000000) (Money 50000000))

-- | A firm line, written and signed at the same share.
signedLine :: Text -> Rational -> Line
signedLine market share =
  let line = unwrap (mkLine market FollowLine (Percent (fromRational share)))
   in unwrap (setSignedShare False (Percent (fromRational share)) line)

-- | A firm line that is written but not signed.
writtenLine :: Text -> Rational -> Line
writtenLine market share = unwrap (mkLine market FollowLine (Percent (fromRational share)))

-- | An indication: written but not firm.
indicationLine :: Text -> Rational -> Line
indicationLine market share = unwrap (setFirmness IndicationOnly (writtenLine market share))

mrcWith :: Text -> Layer -> Maybe Percent -> [Line] -> GridMrc
mrcWith name layer order marketLines =
  GridMrc {gridMrcId = MrcId name, gridMrcLayer = layer, gridMrcOrder = order, gridMrcLines = marketLines}

spec :: Spec
spec = do
  describe "moving forward a stage" $ do
    it "moves Initiation to Client Intake with no condition" $ do
      advanceStage grid broker facts Initiation `shouldBe` Right ClientIntake

    it "refuses to leave Client Intake until screening has run" $ do
      advanceStage grid broker facts {factsScreening = NotScreened} ClientIntake `shouldBe` Left ScreeningNotDone
      advanceStage grid broker facts ClientIntake `shouldBe` Right PlacementStructure

    it "lets an open sanctions match move through the stages" $ do
      advanceStage grid broker facts {factsScreening = PotentialMatch []} ClientIntake
        `shouldBe` Right PlacementStructure

    it "refuses to leave Placement Structure with no layer" $ do
      advanceStage grid broker facts {factsLayerCount = 0} PlacementStructure `shouldBe` Left NoLayerYet
      advanceStage grid broker facts PlacementStructure `shouldBe` Right Marketing

    it "refuses to leave Marketing with no written line" $ do
      advanceStage grid broker facts {factsWrittenLineCount = 0} Marketing `shouldBe` Left NoWrittenLineYet
      advanceStage grid broker facts Marketing `shouldBe` Right Quoting

    it "moves Quoting to Firm Order with no condition" $ do
      advanceStage grid broker facts Quoting `shouldBe` Right FirmOrder

    it "has no button at Firm Order or Bound" $ do
      advanceStage grid broker facts FirmOrder `shouldBe` Left (StageHasNoButton FirmOrder)
      advanceStage grid broker facts Bound `shouldBe` Left (StageHasNoButton Bound)

    it "needs the Advance a stage permission" $ do
      advanceStage grid readOnly facts Initiation `shouldBe` Left (NotPermitted AdvanceStage ReadOnly)
      advanceStage grid (broker {userIsActive = False}) facts Initiation `shouldBe` Left UserNotActive

  describe "moving back a stage" $ do
    it "moves back exactly one stage" $ do
      moveBackStage grid broker facts Quoting `shouldBe` Right Marketing
      moveBackStage grid broker facts FirmOrder `shouldBe` Right Quoting

    it "cannot go back from the first stage" $ do
      moveBackStage grid broker facts Initiation `shouldBe` Left AlreadyAtFirstStage

    it "is refused while a Bound confirmation stands" $ do
      moveBackStage grid broker facts {factsBoundConfirmations = 1} FirmOrder `shouldBe` Left BoundConfirmationStands

    it "is refused while the grid is Final" $ do
      moveBackStage grid broker facts {factsGridFinal = True} FirmOrder `shouldBe` Left GridIsFinal

    it "needs the Advance a stage permission" $ do
      moveBackStage grid readOnly facts Quoting `shouldBe` Left (NotPermitted AdvanceStage ReadOnly)

  describe "what stops Mark grid Final" $ do
    it "lets a fully signed placement through" $ do
      finalBlocks today NoMatch [mrcWith "M01" upperLayer (Just (Percent 100)) [signedLine "A" 60, signedLine "B" 40]]
        `shouldBe` []

    it "does not look at an MRC that has no order" $ do
      finalBlocks today NoMatch [mrcWith "M01" upperLayer Nothing [signedLine "A" 50]] `shouldBe` []

    it "stops an order above the capacity secured, and reports indications" $ do
      let mrc = mrcWith "M01" upperLayer (Just (Percent 100)) [signedLine "A" 50, indicationLine "B" 40]
      finalBlocks today NoMatch [mrc]
        `shouldBe` [OrderAboveCapacityOn (MrcId "M01") (Percent 100) (Percent 50) (Percent 40)]

    it "stops an MRC that is not signed to its order" $ do
      let mrc = mrcWith "M01" upperLayer (Just (Percent 100)) [writtenLine "A" 60, writtenLine "B" 60, signedLine "C" 10]
      finalBlocks today NoMatch [mrc]
        `shouldBe` [NotSignedToOrderOn (MrcId "M01") (Percent 100) (Percent 10)]

    it "stops orders over 100% in one layer group" $ do
      let first = mrcWith "M01" upperLayer (Just (Percent 60)) [signedLine "A" 60]
          second = mrcWith "M02" upperLayer (Just (Percent 60)) [signedLine "B" 60]
      finalBlocks today NoMatch [first, second]
        `shouldBe` [GroupOrdersAbove100 (layerGroupKey upperLayer) (Percent 120)]

    it "allows orders of 100% in two different layer groups" $ do
      let first = mrcWith "M01" upperLayer (Just (Percent 100)) [signedLine "A" 100]
          second = mrcWith "M02" topLayer (Just (Percent 100)) [signedLine "B" 100]
      finalBlocks today NoMatch [first, second] `shouldBe` []

    it "stops an open sanctions match, and a confirmed one" $ do
      let mrc = mrcWith "M01" upperLayer (Just (Percent 100)) [signedLine "A" 100]
      finalBlocks today (PotentialMatch []) [mrc] `shouldBe` [SanctionsMatchOpen]
      finalBlocks today (MatchConfirmed [] someDecision) [mrc] `shouldBe` [SanctionsMatchConfirmed]

    it "stops a placement that has not been screened at all" $ do
      let mrc = mrcWith "M01" upperLayer (Just (Percent 100)) [signedLine "A" 100]
      finalBlocks today NotScreened [mrc] `shouldBe` [SanctionsNotScreened]

    it "lets only a clear result or a cleared match through" $ do
      let mrc = mrcWith "M01" upperLayer (Just (Percent 100)) [signedLine "A" 100]
      finalBlocks today NoMatch [mrc] `shouldBe` []
      finalBlocks today (MatchCleared [] someDecision) [mrc] `shouldBe` []
      finalBlocks today (PotentialMatch []) [mrc] `shouldNotBe` []
      finalBlocks today (MatchConfirmed [] someDecision) [mrc] `shouldNotBe` []
      finalBlocks today NotScreened [mrc] `shouldNotBe` []

    it "does not stop a cleared match" $ do
      let mrc = mrcWith "M01" upperLayer (Just (Percent 100)) [signedLine "A" 100]
      finalBlocks today (MatchCleared [] someDecision) [mrc] `shouldBe` []

    it "stops a grid with nothing signed" $ do
      finalBlocks today NoMatch [] `shouldBe` [NothingSigned]

    it "lists every reason at once" $ do
      let mrc = mrcWith "M01" upperLayer (Just (Percent 100)) [writtenLine "A" 100]
      finalBlocks today (PotentialMatch []) [mrc]
        `shouldBe` [NotSignedToOrderOn (MrcId "M01") (Percent 100) (Percent 0), SanctionsMatchOpen, NothingSigned]

  describe "marking the grid Final" $ do
    let readyMrc = mrcWith "M01" upperLayer (Just (Percent 100)) [signedLine "A" 100]

    it "succeeds for a user with the permission when nothing blocks" $ do
      markGridFinal grid broker today NoMatch [readyMrc] `shouldBe` Right ()

    it "needs the Mark a grid Final permission" $ do
      markGridFinal grid readOnly today NoMatch [readyMrc] `shouldBe` Left [NotPermitted MarkGridFinal ReadOnly]

    it "refuses an unscreened placement even when everything else is in order" $ do
      markGridFinal grid broker today NotScreened [readyMrc] `shouldBe` Left [SanctionsNotScreened]

    it "lists the missing screening with the other reasons" $ do
      markGridFinal grid broker today NotScreened [] `shouldBe` Left [SanctionsNotScreened, NothingSigned]

    it "returns every reason when it is refused" $ do
      markGridFinal grid broker today (PotentialMatch []) [] `shouldBe` Left [SanctionsMatchOpen, NothingSigned]

  describe "reopening the grid" $ do
    it "reopens a Final grid" $ do
      reopenGrid grid broker facts {factsGridFinal = True} `shouldBe` Right ()

    it "is refused for a grid that is not Final" $ do
      reopenGrid grid broker facts `shouldBe` Left GridNotFinal

    it "is refused while a Bound confirmation stands" $ do
      reopenGrid grid broker facts {factsGridFinal = True, factsBoundConfirmations = 2} `shouldBe` Left BoundConfirmationStands

    it "needs the Mark a grid Final permission" $ do
      reopenGrid grid readOnly facts {factsGridFinal = True} `shouldBe` Left (NotPermitted MarkGridFinal ReadOnly)

  describe "peer review" $ do
    let sentByExecutive = [MrcSent (MrcId "M01") (UserId 2) today "MRC Builder"]

    it "can be given by a user who sent nothing" $ do
      givePeerReview grid broker today sentByExecutive Nothing `shouldBe` Right (PeerReview (UserId 1) today)

    it "can be given before any MRC is sent" $ do
      givePeerReview grid executive today [] Nothing `shouldBe` Right (PeerReview (UserId 2) today)

    it "is given only once per placement" $ do
      givePeerReview grid manager today [] (Just (PeerReview (UserId 1) today)) `shouldBe` Left PeerReviewAlreadyGiven

    it "is refused to the user who sent an MRC, naming it" $ do
      givePeerReview grid executive today sentByExecutive Nothing `shouldBe` Left (ReviewerSentMrcs [MrcId "M01"])

    it "needs the Give peer review permission" $ do
      givePeerReview grid readOnly today [] Nothing `shouldBe` Left (NotPermitted GivePeerReview ReadOnly)

  describe "sending an MRC for creation" $ do
    it "is refused to a Broker, always" $ do
      sendMrcForCreation grid broker today "MRC Builder" (MrcId "M01") Nothing []
        `shouldBe` Left (NotPermitted CreateMrc Broker)

    it "records who sent it, when and how" $ do
      sendMrcForCreation grid executive today "MRC Builder" (MrcId "M01") Nothing []
        `shouldBe` Right [MrcSent (MrcId "M01") (UserId 2) today "MRC Builder"]

    it "is refused to the person who gave the peer review" $ do
      sendMrcForCreation grid executive today "MRC Builder" (MrcId "M01") (Just (PeerReview (UserId 2) today)) []
        `shouldBe` Left MrcSenderIsTheReviewer

    it "is allowed to someone else after a peer review" $ do
      sendMrcForCreation grid manager today "MRC Builder" (MrcId "M01") (Just (PeerReview (UserId 2) today)) []
        `shouldBe` Right [MrcSent (MrcId "M01") (UserId 3) today "MRC Builder"]

    it "replaces the record when the same MRC is sent again" $ do
      let first = unwrap (sendMrcForCreation grid executive today "MRC Builder" (MrcId "M01") Nothing [])
          second = unwrap (sendMrcForCreation grid manager today "MRC Builder" (MrcId "M01") Nothing first)
      second `shouldBe` [MrcSent (MrcId "M01") (UserId 3) today "MRC Builder"]

  describe "Bound confirmation" $ do
    let review = PeerReview (UserId 2) today
        readyContext = BindContext {bindGridFinal = True, bindPeerReview = Just review, bindScreening = NoMatch}
        signedMrc = MrcBinding (MrcId "M01") (Percent 100) Nothing
        indicationOnly = MrcBinding (MrcId "M02") (Percent 0) Nothing
        confirmed = signedMrc {mrcBindingConfirmation = Just (BoundConfirmation (UserId 1) today PlatformPPL)}

    it "confirms an MRC on a platform, recording who and when" $ do
      confirmBound grid broker today PlatformPPL readyContext signedMrc `shouldBe` Right confirmed

    it "is refused until the grid is Final" $ do
      confirmBound grid broker today PlatformPPL readyContext {bindGridFinal = False} signedMrc `shouldBe` Left GridNotFinal

    it "is refused until the peer review is given" $ do
      confirmBound grid broker today PlatformPPL readyContext {bindPeerReview = Nothing} signedMrc `shouldBe` Left PeerReviewMissing

    it "is refused while a sanctions match is open or confirmed" $ do
      confirmBound grid broker today PlatformPPL readyContext {bindScreening = PotentialMatch []} signedMrc
        `shouldBe` Left SanctionsMatchOpen
      confirmBound grid broker today PlatformPPL readyContext {bindScreening = MatchConfirmed [] someDecision} signedMrc
        `shouldBe` Left SanctionsMatchConfirmed

    it "is refused for a placement that has not been screened" $ do
      confirmBound grid broker today PlatformPPL readyContext {bindScreening = NotScreened} signedMrc
        `shouldBe` Left SanctionsNotScreened

    it "is allowed after a clear result" $ do
      confirmBound grid broker today PlatformPPL readyContext {bindScreening = NoMatch} signedMrc
        `shouldBe` Right confirmed

    it "reports the earlier gates first: not Final, then no peer review, then not screened" $ do
      confirmBound grid broker today PlatformPPL readyContext {bindGridFinal = False, bindScreening = NotScreened} signedMrc
        `shouldBe` Left GridNotFinal
      confirmBound grid broker today PlatformPPL readyContext {bindPeerReview = Nothing, bindScreening = NotScreened} signedMrc
        `shouldBe` Left PeerReviewMissing

    it "refuses confirming all when the placement has not been screened" $ do
      confirmAllBound grid broker today PlatformPPL readyContext {bindScreening = NotScreened} [signedMrc]
        `shouldBe` Left SanctionsNotScreened

    it "is allowed after a cleared match" $ do
      confirmBound grid broker today PlatformPPL readyContext {bindScreening = MatchCleared [] someDecision} signedMrc
        `shouldBe` Right confirmed

    it "is refused for an MRC with nothing signed (an indication)" $ do
      confirmBound grid broker today PlatformPPL readyContext indicationOnly `shouldBe` Left (NothingSignedOn (MrcId "M02"))

    it "needs the Confirm bound permission" $ do
      confirmBound grid readOnly today PlatformPPL readyContext signedMrc `shouldBe` Left (NotPermitted ConfirmBound ReadOnly)

    it "confirms all open MRCs at once, skipping unsigned ones and keeping earlier confirmations" $ do
      let earlier = BoundConfirmation (UserId 3) today PlatformWhitespace
          alreadyBound = MrcBinding (MrcId "M03") (Percent 50) (Just earlier)
          result = unwrap (confirmAllBound grid broker today PlatformPPL readyContext [signedMrc, indicationOnly, alreadyBound])
      map mrcBindingConfirmation result
        `shouldBe` [Just (BoundConfirmation (UserId 1) today PlatformPPL), Nothing, Just earlier]

    it "refuses confirm-all under the same conditions" $ do
      confirmAllBound grid broker today PlatformPPL readyContext {bindGridFinal = False} [signedMrc] `shouldBe` Left GridNotFinal

    it "can be withdrawn by someone who may confirm bound" $ do
      withdrawBound grid manager confirmed `shouldBe` Right signedMrc
      withdrawBound grid readOnly confirmed `shouldBe` Left (NotPermitted ConfirmBound ReadOnly)

  describe "when the placement is Bound" $ do
    let bound = Just (BoundConfirmation (UserId 1) today PlatformPPL)
        one = MrcBinding (MrcId "M01") (Percent 60) bound
        two = MrcBinding (MrcId "M02") (Percent 40) Nothing
        unsignedMrc = MrcBinding (MrcId "M03") (Percent 0) Nothing

    it "has nothing to bind when nothing is signed" $ do
      bindingStatus [unsignedMrc] `shouldBe` NothingToBind
      bindingStatus [] `shouldBe` NothingToBind

    it "is not bound while no MRC is confirmed" $ do
      bindingStatus [two] `shouldBe` NoneBound

    it "is partly bound while some are confirmed" $ do
      bindingStatus [one, two] `shouldBe` PartlyBound 1 2

    it "is bound when every MRC with signed lines is confirmed, ignoring unsigned MRCs" $ do
      bindingStatus [one, unsignedMrc] `shouldBe` AllBound

    it "counts the confirmations that stand" $ do
      boundConfirmationCount [one, two, unsignedMrc] `shouldBe` 1

    it "moves Firm Order to Bound, and back again when one is withdrawn" $ do
      stageAfterBinding AllBound FirmOrder `shouldBe` Bound
      stageAfterBinding (PartlyBound 1 2) Bound `shouldBe` FirmOrder
      stageAfterBinding NoneBound Bound `shouldBe` FirmOrder

    it "leaves earlier stages alone" $ do
      stageAfterBinding AllBound Quoting `shouldBe` Quoting

  describe "labels" $ do
    it "names the seven stages in order" $ do
      map stageLabel [minBound .. maxBound]
        `shouldBe` ["Initiation", "Client Intake", "Placement Structure", "Marketing", "Quoting", "Firm Order", "Bound"]
