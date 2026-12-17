{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the engine-wide error type and its plain-English messages.
module ValidationSpec (spec) where

import qualified Data.Text as T
import Data.Time (fromGregorian)
import Test.Hspec
import Workbench.Deductible
import Workbench.Currency (Currency (..))
import Workbench.Gates
import Workbench.Identifiers (EndorsementId (..), MrcId (..))
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Peril
import Workbench.Permissions
import Workbench.PostBind
import Workbench.Pricing
import Workbench.Pricing.Renewal
import Workbench.Render.Invoice (InvoiceError (..))
import Workbench.QuoteTotal
import Workbench.ClaimRecovery
import Workbench.Signing
import Workbench.Tax
import Workbench.Sov.Import (ImportError (..))
import Workbench.Validation

spec :: Spec
spec = do
  describe "severity" $ do
    it "treats refusals as errors" $ do
      severityOf (LayerProblem (LimitMustBePositive (Money 0))) `shouldBe` SeverityError
      severityOf (GateProblem SanctionsMatchOpen) `shouldBe` SeverityError
      severityOf (GateProblem SanctionsNotScreened) `shouldBe` SeverityError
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

    it "explains a placement that has not been screened, for both Final and Bound" $ do
      explain (GateProblem SanctionsNotScreened) `shouldSatisfy` T.isInfixOf "has not been run"
      explain (GateProblem SanctionsNotScreened) `shouldSatisfy` T.isInfixOf "confirmed bound"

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

  describe "peril, deductible and tax refusals" $ do
    it "explains every kind of refusal in plain words" $ do
      let texts =
            map explain
              [ PerilProblem (SublimitMustBePositive PerilFlood (Money 0))
              , PerilProblem (ProgrammeLimitMustBePositive (Money 0))
              , PerilProblem (SublimitAboveProgrammeLimit PerilFlood (Money 60) (Money 50))
              , PerilProblem (OverallAggregateMustBePositive (Money 0))
              , PerilProblem (OverallAggregateBelowProgrammeLimit (Money 40) (Money 50))
              , PerilProblem (DuplicateSublimit PerilFlood SublimitAnnualAggregate)
              , PerilProblem (LossCannotBeNegative (Money (-1)))
              , DeductibleProblem (FlatDeductibleCannotBeNegative (Money (-1)))
              , DeductibleProblem (PercentageMustBeAboveNilUpTo100 (Percent 0))
              , DeductibleProblem (MinimumCannotBeNegative (Money (-1)))
              , DeductibleProblem (MaximumCannotBeNegative (Money (-1)))
              , DeductibleProblem (MinimumAboveMaximum (Money 2) (Money 1))
              , DeductibleProblem LocationNameMissing
              , DeductibleProblem (ValueCannotBeNegative "A" (Money (-1)))
              , DeductibleProblem (LossAmountCannotBeNegative "A" (Money (-1)))
              , DeductibleProblem (DuplicateExposureLocation "A")
              , DeductibleProblem (DuplicateLossLocation "A")
              , DeductibleProblem (LossAtUnknownLocation "A")
              , DeductibleProblem (DuplicateRuleForPeril PerilFlood)
              , TaxProblem (StateCodeInvalid "Florida")
              , TaxProblem (TaxRateOutOfRange "Levy" (Percent 101))
              , TaxProblem TaxComponentNameMissing
              , TaxProblem (TaxableFeesCannotBeNegative (Money (-1)))
              , TaxProblem (DuplicateStateRule floridaState (fromGregorian 2025 7 1))
              , TaxProblem (ScheduleEndsBeforeItStarts floridaState (fromGregorian 2025 7 1) (fromGregorian 2025 6 30))
              , TaxProblem (NoScheduleInForce floridaState (fromGregorian 2023 12 31))
              ]
      all (not . T.null) texts `shouldBe` True

    it "names the state and the date when no tax schedule is in force" $ do
      let text = explain (TaxProblem (NoScheduleInForce floridaState (fromGregorian 2023 12 31)))
      text `shouldSatisfy` T.isInfixOf "FL"
      text `shouldSatisfy` T.isInfixOf "2023-12-31"

    it "names the state and the day of a duplicate schedule version" $ do
      let text = explain (TaxProblem (DuplicateStateRule floridaState (fromGregorian 2025 7 1)))
      text `shouldSatisfy` T.isInfixOf "FL"
      text `shouldSatisfy` T.isInfixOf "2025-07-01"

    it "says when a schedule ends before it starts" $ do
      explain (TaxProblem (ScheduleEndsBeforeItStarts floridaState (fromGregorian 2025 7 1) (fromGregorian 2025 6 30)))
        `shouldSatisfy` T.isInfixOf "before it starts"

    it "tells the broker to add a state that is missing from the tax table" $ do
      case mkStateCode "WA" of
        Right washington ->
          explain (TaxProblem (StateNotInTable washington)) `shouldSatisfy` T.isInfixOf "WA"
        Left _ -> expectationFailure "WA is a valid state code"

    it "says a sublimit is a cap inside the limit" $ do
      explain (PerilProblem (SublimitAboveProgrammeLimit PerilFlood (Money 60) (Money 50)))
        `shouldSatisfy` T.isInfixOf "never extra limit"

    it "treats these refusals as blocking" $ do
      isBlocking (PerilProblem (LossCannotBeNegative (Money (-1)))) `shouldBe` True
      isBlocking (DeductibleProblem LocationNameMissing) `shouldBe` True
      isBlocking (TaxProblem TaxComponentNameMissing) `shouldBe` True

  describe "quote refusals" $ do
    it "explains every kind of quote refusal in plain words" $ do
      let texts =
            map
              explain
              [ QuoteProblem QuoteHasNoMrcs
              , QuoteProblem (QuoteMixedCurrencies [USD, CAD])
              , QuoteProblem QuoteFeeNameMissing
              , QuoteProblem (QuoteFeeCannotBeNegative "Policy fee" (Money (-1)))
              , QuoteProblem (QuoteFeeMarketNameMissing "Inspection fee")
              , QuoteProblem (QuoteFeeMarketNotOnQuote "Inspection fee" "Ghost Re")
              , QuoteProblem (QuoteTaxProblem (TaxableFeesCannotBeNegative (Money (-1))))
              ]
      all (not . T.null) texts `shouldBe` True

    it "names the currencies and says nothing is converted" $ do
      let text = explain (QuoteProblem (QuoteMixedCurrencies [USD, CAD]))
      text `shouldSatisfy` T.isInfixOf "USD"
      text `shouldSatisfy` T.isInfixOf "CAD"
      text `shouldSatisfy` T.isInfixOf "nothing is converted"

    it "treats a quote refusal as blocking" $ do
      isBlocking (QuoteProblem QuoteHasNoMrcs) `shouldBe` True

  describe "change after Final refusals" $ do
    it "explains every kind of refusal in plain words" $ do
      let texts =
            map
              (explain . GateProblem)
              [ ChangeNeedsReason
              , MrcBoundUseEndorsement (MrcId "M01")
              , NothingToChange
              , NoSuchLineOn (MrcId "M01") 4
              , LineChangeRefused 0 (WrittenBelowSigned (Percent 50) (Percent 60))
              , ClearNeedsReviewNote
              , CannotClearOwnChange (UserId 1)
              , ClearBlockedNotSignedToOrder (MrcId "M01") (NotSignedToOrder (Percent 90))
              ]
      all (not . T.null) texts `shouldBe` True

    it "points a Bound MRC to an endorsement" $ do
      explain (GateProblem (MrcBoundUseEndorsement (MrcId "M01"))) `shouldSatisfy` T.isInfixOf "endorsement"

    it "numbers lines from 1 for the user" $ do
      explain (GateProblem (NoSuchLineOn (MrcId "M01") 4)) `shouldSatisfy` T.isInfixOf "line 5"

  describe "renewal refusals" $ do
    it "explains every kind of renewal refusal in plain words" $ do
      let texts =
            map
              explain
              [ RenewalProblem (ExpiringTivNotPositive (Money 0))
              , RenewalProblem (RenewalTivNotPositive (Money 0))
              , RenewalProblem (ExpiringPremiumNotPositive (Money 0))
              , RenewalProblem (RenewalPremiumNegative (Money (-1)))
              , RenewalProblem (RenewalCurrencyMismatch USD CAD)
              , RenewalProblem (TargetChangeBelowMinus100 (Percent (-120)))
              , RenewalProblem FlatRatePremiumIsNil
              ]
      all (not . T.null) texts `shouldBe` True
    it "names both currencies on a mismatch" $ do
      let text = explain (RenewalProblem (RenewalCurrencyMismatch USD CAD))
      text `shouldSatisfy` T.isInfixOf "USD"
      text `shouldSatisfy` T.isInfixOf "CAD"

  describe "invoice refusals" $ do
    it "explains every kind of invoice refusal in plain words" $ do
      let day = fromGregorian 2026 6 15
          texts =
            map
              explain
              [ InvoiceProblem InvoiceClientIdMissing
              , InvoiceProblem InvoicePlacementIdMissing
              , InvoiceProblem InvoiceInsuredNameMissing
              , InvoiceProblem (InvoicePolicyPeriodBackwards day (fromGregorian 2026 6 1))
              , InvoiceProblem (InvoiceTaxDateMismatch day (fromGregorian 2025 1 1))
              ]
      all (not . T.null) texts `shouldBe` True

    it "names both dates when the tax date does not match inception" $ do
      let text = explain (InvoiceProblem (InvoiceTaxDateMismatch (fromGregorian 2026 6 15) (fromGregorian 2025 1 1)))
      text `shouldSatisfy` T.isInfixOf "2026-06-15"
      text `shouldSatisfy` T.isInfixOf "2025-01-01"

    it "says the flag stays, and why, when the MRC is not signed to order" $ do
      explain (GateProblem (ClearBlockedNotSignedToOrder (MrcId "M01") (NotSignedToOrder (Percent 90))))
        `shouldSatisfy` T.isInfixOf "M01"
      explain (GateProblem (CannotClearOwnChange (UserId 1))) `shouldSatisfy` T.isInfixOf "second qualified user"

  describe "claim refusals" $ do
    it "explains every kind of claim refusal in plain words" $ do
      let day = fromGregorian 2026 6 15
      let texts =
            map
              explain
              [ ClaimProblem (LayerHasNoSignedLines (Money 0) (Money 1000))
              , ClaimProblem (PolicyPeriodBackwards day day)
              , ClaimProblem (DateOfLossOutsidePolicyPeriod day day day)
              , ClaimProblem (DeductibleRuleForOtherPeril PerilFlood PerilEarthquake)
              , ClaimProblem (LayerInOtherCurrency USD (Money 0) (Money 1000))
              , ClaimProblem (TowerLayersOverlap (Money 0) (Money 1000) (Money 0))
              , ClaimProblem (TowerSliceOversubscribed (Money 0) (Money 1000) (Percent 120))
              , ClaimProblem OccurrenceHasNoPerils
              , ClaimProblem (PerilAppearsTwice PerilFlood)
              , ClaimProblem (ClaimDeductibleProblem LocationNameMissing)
              , ClaimProblem (ClaimPerilProblem (LossCannotBeNegative (Money (-1))))
              ]
      all (not . T.null) texts `shouldBe` True

    it "says what an oversubscribed slice takes, and where" $ do
      let text = explain (ClaimProblem (TowerSliceOversubscribed (Money 0) (Money 25000000) (Percent 120)))
      text `shouldSatisfy` T.isInfixOf "more than 100%"
      text `shouldSatisfy` T.isInfixOf "120%"

    it "explains a slice share out of range" $ do
      explain (LayerProblem (SliceShareOutOfRange (Percent 0))) `shouldSatisfy` T.isInfixOf "at most 100%"

    it "says an overlapping tower would pay the loss twice" $ do
      explain (ClaimProblem (TowerLayersOverlap (Money 0) (Money 1000) (Money 0)))
        `shouldSatisfy` T.isInfixOf "paid twice"

    it "treats a claim refusal as blocking" $ do
      isBlocking (ClaimProblem (PolicyPeriodBackwards (fromGregorian 2026 1 1) (fromGregorian 2025 1 1))) `shouldBe` True

-- | A valid state code for the tax messages.
floridaState :: StateCode
floridaState = either (const (error "FL is a valid state code")) id (mkStateCode "FL")
