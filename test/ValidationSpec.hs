{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the engine-wide error type and its plain-English messages.
module ValidationSpec (spec) where

import qualified Data.Text as T
import Test.Hspec
import Workbench.Gates
import Workbench.Identifiers (EndorsementId (..), MrcId (..))
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Permissions
import Workbench.PostBind
import Workbench.Pricing
import Workbench.Signing
import Workbench.Sov.Import (ImportError (..))
import Workbench.Validation

spec :: Spec
spec = do
  describe "severity" $ do
    it "treats refusals as errors" $ do
      severityOf (LayerProblem (LimitMustBePositive (Money 0))) `shouldBe` SeverityError
      severityOf (GateProblem SanctionsMatchOpen) `shouldBe` SeverityError
      isBlocking (PricingProblem (PremiumCannotBeNegative (Money (-1)))) `shouldBe` True

    it "treats an Excess of Loss attaching at nil as an amber note, not a refusal" $ do
      severityOf (LayerNote ExcessOfLossAttachesAtZero) `shouldBe` SeverityWarning
      isBlocking (LayerNote ExcessOfLossAttachesAtZero) `shouldBe` False

    it "treats a section division difference as an amber note" $ do
      severityOf (DivisionNote (Money 100)) `shouldBe` SeverityWarning
      divisionFinding (DivisionDifference (Money 100)) `shouldBe` Just (DivisionNote (Money 100))
      divisionFinding DivisionAgrees `shouldBe` Nothing
      divisionFinding DivisionNotChecked `shouldBe` Nothing

    it "separates blocking findings from notes" $ do
      let findings = [LayerNote ExcessOfLossAttachesAtZero, GateProblem NothingSigned]
      blockingOnly findings `shouldBe` [GateProblem NothingSigned]
      hasBlocking findings `shouldBe` True
      hasBlocking [LayerNote ExcessOfLossAttachesAtZero] `shouldBe` False
      hasBlocking [] `shouldBe` False

  describe "combining results from different modules" $ do
    it "lifts a layer refusal into the engine-wide error" $ do
      liftError LayerProblem (mkLayer Primary (Money 25000000) (Money 5))
        `shouldBe` Left (LayerProblem (MustAttachAtZero Primary (Money 5)))

    it "passes a success through unchanged" $ do
      liftError LayerProblem (Right (3 :: Int)) `shouldBe` Right 3

  describe "explanations" $ do
    it "says what is wrong with a signed share above the written share" $ do
      explain (LineProblem (SignedAboveWritten (Percent 30) (Percent 25)))
        `shouldSatisfy` T.isInfixOf "cannot sign more than it wrote"

    it "explains the peer review rule by naming the MRC" $ do
      explain (GateProblem (ReviewerSentMrcs [MrcId "SC-000031-P02-M01"]))
        `shouldSatisfy` T.isInfixOf "SC-000031-P02-M01"

    it "explains an order above capacity with the indication share" $ do
      let text = explain (GateProblem (OrderAboveCapacityOn (MrcId "M01") (Percent 100) (Percent 50) (Percent 40)))
      text `shouldSatisfy` T.isInfixOf "indication only"
      text `shouldSatisfy` T.isInfixOf "M01"

    it "explains the locked cell" $ do
      explain (PermissionProblem (CellIsLocked Broker CreateMrc)) `shouldSatisfy` T.isInfixOf "fixed"

    it "says nothing is blocked for amber notes" $ do
      explain (LayerNote ExcessOfLossAttachesAtZero) `shouldSatisfy` T.isInfixOf "Nothing is blocked"
      explain (DivisionNote (Money 100)) `shouldSatisfy` T.isInfixOf "nothing is blocked"

    it "gives every error a non-empty message" $ do
      let samples =
            [ MoneyProblem (NotANumber "abc")
            , LayerProblem (AttachmentCannotBeNegative (Money (-1)))
            , LineProblem MarketNameMissing
            , SigningProblem (OrderOutOfRange 0)
            , PricingProblem (AmountCannotBeNegative (Money (-1)))
            , ImportProblem EmptyFile
            , PermissionProblem LastActiveAdmin
            , GateProblem (NotPermitted MarkGridFinal ReadOnly)
            , GateProblem (StageHasNoButton FirmOrder)
            ]
      all (not . T.null . explain) samples `shouldBe` True

  describe "post-bind refusals" $ do
    let postBind :: PostBindError -> ValidationError
        postBind = PostBindProblem

    it "explains every kind of post-bind refusal in plain words" $ do
      let ghost = EndorsementId "SC-000036-P01-M01-E99"
          samples =
            [ Refused (NotPermitted RaiseEndorsement ReadOnly)
            , PeriodNotBound
            , PeriodTakesNoEndorsement PeriodCancelled
            , UnknownEndorsementType "Made up"
            , DescriptionRequired
            , ReasonMissing
            , NoMrcTicked
            , UnknownMrc (MrcId "SC-000036-P01-M09")
            , DetailDoesNotMatchType
            , TivCannotBeNegative
            , NewLimitMustBePositive
            , NewAttachmentCannotBeNegative
            , PremiumAmountMustBePositive
            , CancellationCannotBeAdditional
            , EndorsementNotFound ghost
            , EndorsementIsNotOpen Agreed
            , NotInStatus Draft
            , StillNeeded [MissingAgreementBasis, MissingPremiumChoice, MissingPremiumAdjustment]
            , ShareMustBeAboveNilUpTo100 (Percent 0)
            , JoiningMarketMissing
            , ReviewerRaisedChange
            ]
      all (not . T.null . explain . postBind) samples `shouldBe` True

    it "names what is still needed before an endorsement goes for peer review" $ do
      let text = explain (postBind (StillNeeded [MissingAgreementBasis, MissingPremiumChoice]))
      text `shouldSatisfy` T.isInfixOf "agreement"
      text `shouldSatisfy` T.isInfixOf "premium"

    it "treats a post-bind refusal as blocking" $ do
      isBlocking (postBind PeriodNotBound) `shouldBe` True
