{-# LANGUAGE OverloadedStrings #-}

-- | One error type for the whole engine, with plain-English explanations.
--
-- Insurance view: whichever rule says no, the broker reads the same kind
-- of message: what is wrong, on which MRC or layer, and what to do about
-- it. Some findings stop the work (a refusal); others are amber notes that
-- stop nothing, such as an Excess of Loss layer attaching at nil or a
-- section division that does not add up to the MRC premium.
--
-- Haskell view: each module keeps its own small error type, so it stays
-- self-contained and easy to test. 'ValidationError' wraps all of them in
-- one sum type, so a screen or an API has a single thing to show. The
-- severity scale is the one the SOV importer already uses
-- ('Severity' in "Workbench.Sov.Types"): 'SeverityWarning' is amber and
-- 'SeverityError' is a refusal.
module Workbench.Validation
  ( ValidationError (..)
  , Severity (..)
  , severityOf
  , isBlocking
  , explain
    -- * Combining results
  , liftError
  , blockingOnly
  , hasBlocking
  , divisionFinding
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Workbench.Currency (currencyCode)
import Workbench.Deductible
import Workbench.Gates
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Peril
import Workbench.Permissions
import Workbench.PostBind
import Workbench.QuoteTotal
import Workbench.QuoteTotal.InForce
import Workbench.ClaimRecovery
import Workbench.Pricing
import Workbench.Pricing.Renewal
import Workbench.Render.Invoice (InvoiceError (..))
import Workbench.Sanctions
import Workbench.Signing
import Workbench.Tax
import Workbench.Sov.Import (ImportError (..))
import Workbench.Sov.Types (Severity (..), SovWarning (..))

-- | Everything that can go wrong, or deserve a note, anywhere in the engine.
data ValidationError
  = MoneyProblem MoneyError
  | LayerProblem LayerError
  | LayerNote LayerWarning
  | LineProblem LineError
  | SigningProblem SigningError
  | PricingProblem PricingError
  | DivisionNote Money
  -- ^ Sections do not add up to the MRC premium (amber, never a refusal).
  | IdentifierProblem IdentifierError
  | ImportProblem ImportError
  | SovNote SovWarning
  | PermissionProblem PermissionError
  | ScreeningGapProblem ScreeningGap
  | SanctionsProblem SanctionsError
  | GateProblem GateBlock
  | PostBindProblem PostBindError
  | PerilProblem PerilError
  | DeductibleProblem DeductibleError
  | TaxProblem TaxError
  | QuoteProblem QuoteError
  | QuoteInForceProblem QuoteInForceError
  | ClaimProblem ClaimError
  | RenewalProblem RenewalError
  | InvoiceProblem InvoiceError
  deriving (Eq, Show)

-- | How serious a finding is. Notes are amber ('SeverityWarning');
-- everything else is a refusal ('SeverityError').
severityOf :: ValidationError -> Severity
severityOf problem =
  case problem of
    LayerNote _ -> SeverityWarning
    DivisionNote _ -> SeverityWarning
    SovNote warning -> sovWarningSeverity warning
    _ -> SeverityError

-- | Does this finding stop the work? Only 'SeverityError' does.
isBlocking :: ValidationError -> Bool
isBlocking problem = severityOf problem >= SeverityError

-- | Turn the error of one module into the engine-wide error, so results
-- from different modules can be combined in one @do@ block:
--
-- > liftError LayerProblem (mkLayer ExcessOfLoss limit attachment)
liftError :: (problem -> ValidationError) -> Either problem value -> Either ValidationError value
liftError wrap result =
  case result of
    Left problem -> Left (wrap problem)
    Right value -> Right value

-- | Keep only the findings that stop the work.
blockingOnly :: [ValidationError] -> [ValidationError]
blockingOnly = filter isBlocking

-- | Is any finding a refusal?
hasBlocking :: [ValidationError] -> Bool
hasBlocking = any isBlocking

-- | The amber note for a section division that does not agree.
divisionFinding :: DivisionCheck -> Maybe ValidationError
divisionFinding check =
  case check of
    DivisionDifference difference -> Just (DivisionNote difference)
    _ -> Nothing

-- | The sentence the broker reads.
explain :: ValidationError -> Text
explain problem =
  case problem of
    MoneyProblem err -> explainMoney err
    LayerProblem err -> explainLayer err
    LayerNote ExcessOfLossAttachesAtZero ->
      "An Excess of Loss layer normally attaches above nil. Check the layer type or the attachment point. Nothing is blocked."
    LayerNote (SliceUnderSubscribed from to total) ->
      "The layers covering " <> renderMoney from <> " to " <> renderMoney to <> " take " <> renderPercent total
        <> " of the loss between them. The rest stays with the insured. Nothing is blocked."
    LineProblem err -> explainLine err
    SigningProblem err -> explainSigning err
    PricingProblem err -> explainPricing err
    RenewalProblem err -> explainRenewal err
    InvoiceProblem err -> explainInvoice err
    DivisionNote difference ->
      "The sections add up to "
        <> renderMoney difference
        <> " less than the MRC premium. The MRC premium is the figure of record, so nothing is blocked."
    IdentifierProblem err -> T.pack (show err)
    ImportProblem err -> explainImport err
    SovNote warning -> sovWarningMessage warning
    PermissionProblem err -> explainPermission err
    ScreeningGapProblem gap -> explainGap gap
    SanctionsProblem err -> explainSanctions err
    GateProblem block -> explainGate block
    PostBindProblem err -> explainPostBind err
    PerilProblem err -> explainPeril err
    DeductibleProblem err -> explainDeductible err
    TaxProblem err -> explainTax err
    QuoteInForceProblem err -> explainQuoteInForce err
    QuoteProblem err -> explainQuote err
    ClaimProblem err -> explainClaim err

explainMoney :: MoneyError -> Text
explainMoney err =
  case err of
    NotANumber text -> "\"" <> text <> "\" is not a number."
    PercentOutOfRange points -> "A percentage must be between 0 and 100, but this one is " <> T.pack (show points) <> "."

explainLayer :: LayerError -> Text
explainLayer err =
  case err of
    LimitMustBePositive limit -> "A layer limit must be more than nil, but this one is " <> renderMoney limit <> "."
    AttachmentCannotBeNegative attachment -> "An attachment point cannot be below nil, but this one is " <> renderMoney attachment <> "."
    MustAttachAtZero kind attachment ->
      layerTypeLabel kind <> " attaches at nil, but this layer attaches at " <> renderMoney attachment <> "."
    SliceShareOutOfRange share ->
      "A layer's share of its slice must be more than nil and at most 100%, but this one is " <> renderPercent share <> "."

explainLine :: LineError -> Text
explainLine err =
  case err of
    MarketNameMissing -> "A line needs a market name."
    WrittenMustBeMoreThanZero written -> "A written line must be more than nil, but this one is " <> renderPercent written <> "."
    SignedAboveWritten signed written ->
      "A signed share of " <> renderPercent signed <> " is more than the written share of " <> renderPercent written <> ". A carrier cannot sign more than it wrote."
    WrittenBelowSigned written signed ->
      "The written share of " <> renderPercent written <> " would be below the signed share of " <> renderPercent signed <> ". Decrease the signed share first."
    CannotSign IsIndication -> "An indication cannot be signed. Have the market confirm it firm first."
    CannotSign (ValidityLapsed _) -> "This quote is past its valid-until date, so it cannot be signed."
    LineIsNotActive _ -> "This line is not active (not taken up, declined or replaced), so it cannot be changed this way."
    IndicationCannotBeSigned -> "An indication cannot be signed."
    ShareOutOfRange inner -> explainMoney inner
    ApiTermsLocked term ->
      "This line was quoted by the insurer's API, so its " <> lockedTermName term
        <> " is locked. Only the insurer can change it, with a new quote. You can still change the line's status (firm, indication, not taken up) and sign it."
    ApiFirmNeedsConfirmation ->
      "This API line is an indication. To take it back to firm, confirm that the insurer's agreement was received and add a note saying so."
    FirmConfirmationNeedsNote -> "Add a note saying how the insurer's agreement was received before taking this line back to firm."
    LineIsAlreadyFirm -> "This line is already firm."
    NotAnApiLine -> "This line was typed in, not quoted by an insurer's API, so an insurer's reply or electronic decline does not apply to it. Change it by hand, or mark it not taken up."
    CannotDecline status -> "This line is " <> lineStatusWord status <> ", so an insurer's decline cannot be recorded against it."

-- | A line's status as a word in a sentence.
lineStatusWord :: LineStatus -> Text
lineStatusWord status =
  case status of
    StatusWritten -> "written"
    StatusSigned -> "signed"
    StatusBound -> "bound"
    StatusNotTakenUp -> "not taken up"
    StatusDeclined -> "already declined"
    StatusReplaced -> "replaced"

-- | The name of a locked term, in the words a broker uses.
lockedTermName :: LockedTerm -> Text
lockedTermName term =
  case term of
    LockedWritten -> "written share"
    LockedRole -> "role (Lead or Follow)"
    LockedBrokerage -> "brokerage"
    LockedPremium -> "premium"
    LockedValidUntil -> "valid-until date"

explainSigning :: SigningError -> Text
explainSigning err =
  case err of
    OrderOutOfRange points -> "An order must be more than 0% and at most 100%, but this one is " <> T.pack (show points) <> "%."
    LineRefused inner -> explainLine inner

explainPricing :: PricingError -> Text
explainPricing err =
  case err of
    PremiumCannotBeNegative premium -> "A premium cannot be negative, but this one is " <> renderMoney premium <> "."
    BrokerageOutOfRange inner -> "Brokerage is a percentage of premium. " <> explainMoney inner
    AmountCannotBeNegative amount -> "A cap or fee cannot be negative, but this one is " <> renderMoney amount <> "."

explainInvoice :: InvoiceError -> Text
explainInvoice err =
  case err of
    InvoiceClientIdMissing -> "The invoice needs a client ID."
    InvoicePlacementIdMissing -> "The invoice needs a placement ID."
    InvoiceInsuredNameMissing -> "The invoice needs the insured's name."
    InvoiceTaxDateMismatch inception taxDate ->
      "The policy incepts on " <> T.pack (show inception) <> ", but the taxes were worked on the schedule in force on " <> T.pack (show taxDate) <> ". Price the quote again with the inception date."
    InvoicePolicyPeriodBackwards inception expiry ->
      "The policy period ends on " <> T.pack (show expiry) <> ", before it starts on " <> T.pack (show inception) <> "."

explainRenewal :: RenewalError -> Text
explainRenewal err =
  case err of
    ExpiringTivNotPositive tiv ->
      "Last year's TIV must be above nil to compare rates, but it is " <> renderMoney tiv <> "."
    RenewalTivNotPositive tiv ->
      "This year's TIV must be above nil to compare rates, but it is " <> renderMoney tiv <> ". Import this year's schedule first."
    ExpiringPremiumNotPositive premium ->
      "Last year's premium must be above nil to measure a rate change, but it is " <> renderMoney premium <> "."
    RenewalPremiumNegative premium ->
      "This year's premium cannot be negative, but it is " <> renderMoney premium <> "."
    RenewalCurrencyMismatch expiring renewal ->
      "Last year was placed in "
        <> currencyCode expiring
        <> " and this year in "
        <> currencyCode renewal
        <> ". Nothing is converted, so the two years cannot be compared."
    TargetChangeBelowMinus100 target ->
      "A target rate change of " <> renderPercent target <> " would take the premium below nil. The lowest possible is -100%."
    FlatRatePremiumIsNil ->
      "Last year's premium is too small against its TIV to give a flat-rate premium, so no percentage change can be worked out."

explainImport :: ImportError -> Text
explainImport err =
  case err of
    FileTooLarge -> "The file is too large."
    UnsupportedFileType -> "Only .xls, .xlsx and .csv schedules can be imported."
    ExcelNotYetSupported -> "Excel files are not read yet. Save the schedule as CSV and import that."
    FileUnreadable reason -> "The file could not be read: " <> reason
    EmptyFile -> "The file is empty."
    TooManyRows -> "The file has too many rows."
    TooManyColumns -> "The file has too many columns."
    NoHeaderRow -> "No heading row was found."
    NoDataRows -> "The schedule has headings but no locations."

explainPermission :: PermissionError -> Text
explainPermission err =
  case err of
    OnlyAnAdminMayChange -> "Only an active Admin can change this."
    CellIsLocked role action ->
      "The cell for " <> roleLabel role <> " and \"" <> actionLabel action <> "\" is fixed, and an Admin cannot change it."
    UserNotFound _ -> "That user does not exist."
    CannotDeactivateYourself -> "You cannot deactivate your own account."
    LastActiveAdmin -> "This is the last active Admin. Make another user an Admin before deactivating this one."
    UnknownTaskType name -> "\"" <> name <> "\" is not a task type."
    CannotHoldTask kind role ->
      roleLabel role <> " cannot be given \"" <> taskKindLabel kind <> "\" tasks."

explainGap :: ScreeningGap -> Text
explainGap gap =
  case gap of
    BrokerNameMissing -> "Sanctions screening needs the producing broker's name."
    BrokerCountryMissing -> "Sanctions screening needs the producing broker's country."
    InsuredNameMissing -> "Sanctions screening needs the original insured's name."
    InsuredStreetMissing -> "Sanctions screening needs the original insured's street."
    InsuredCountryMissing -> "Sanctions screening needs the original insured's country."

explainSanctions :: SanctionsError -> Text
explainSanctions err =
  case err of
    NotAllowedToDecide -> "Your role cannot decide a sanctions match."
    ReasonRequired -> "A reason is required to clear or confirm a sanctions match."
    NoOpenMatch -> "There is no open sanctions match to decide."

explainGate :: GateBlock -> Text
explainGate block =
  case block of
    NotPermitted action role ->
      "Your role (" <> roleLabel role <> ") cannot do this: " <> T.toLower (actionLabel action) <> "."
    UserNotActive -> "This user is not active."
    ScreeningNotDone -> "Capture both parties on Client and insureds first: sanctions screening then runs by itself."
    NoLayerYet -> "Add at least one layer on the Placement structure tab first."
    NoWrittenLineYet -> "Record at least one written line first."
    StageHasNoButton stage ->
      stageLabel stage <> " has no Advance button. The placement moves to Bound when every MRC has a Bound confirmation."
    AlreadyAtFirstStage -> "The placement is at the first stage."
    BoundConfirmationStands -> "A Bound confirmation stands on this placement. Withdraw it first."
    GridIsFinal -> "The grid of record is marked Final. Reopen it first."
    GridNotFinal -> "The grid of record is not marked Final."
    OrderAboveCapacityOn mrc order capacity indications ->
      "The order of " <> renderPercent order <> " on " <> mrcText mrc
        <> " is above the capacity secured of " <> renderPercent capacity
        <> (if indications > Percent 0 then " (" <> renderPercent indications <> " more is indication only and does not count)" else "")
        <> ". Lower the order to the capacity secured, or have the indication confirmed firm."
    NotSignedToOrderOn mrc order signed ->
      mrcText mrc <> " is not signed to its order: ordered " <> renderPercent order <> ", signed " <> renderPercent signed <> "."
    GroupOrdersAbove100 _ total ->
      "Orders in one layer group total " <> renderPercent total <> ", which is more than 100%."
    SanctionsNotScreened ->
      "Sanctions screening has not been run on this placement. Capture both parties on Client and insureds so it can run, and wait for a clear result, before the grid is marked Final or an MRC is confirmed bound."
    SanctionsMatchOpen ->
      "A potential sanctions match is open on this placement. It must be cleared before the grid is marked Final or an MRC is confirmed bound."
    SanctionsMatchConfirmed ->
      "A sanctions match is confirmed on this placement. It cannot be marked Final or bound."
    NothingSigned -> "No signed lines yet, so there is nothing to mark Final."
    PeerReviewAlreadyGiven -> "The peer review has already been given on this placement."
    ReviewerSentMrcs mrcs ->
      "You sent " <> T.intercalate ", " (map mrcText mrcs) <> " for creation, so the peer review must come from another user who may give it."
    MrcSenderIsTheReviewer ->
      "You gave the peer review on this placement, so you cannot send one of its MRCs for creation."
    PeerReviewMissing -> "The placement needs its peer review before an MRC can be confirmed bound."
    NothingSignedOn mrc -> mrcText mrc <> " has nothing signed (an indication, perhaps), so it cannot be bound."
    ClearNeedsReviewNote -> "Clearing the Changed after Final flag needs a review note saying why the change is in order."
    CannotClearOwnChange _ -> "The person who changed the line cannot clear the flag. A second qualified user has to review the change and clear it."
    ClearBlockedNotSignedToOrder mrc _ ->
      "The flag stays: " <> mrcIdText mrc <> " is not signed to its order. Put the line shares right first, then clear the flag."
    ChangeNeedsReason -> "A change to a line after Final needs a reason. It is written to the log with the change."
    MrcBoundUseEndorsement mrc ->
      mrcText mrc <> " has a Bound confirmation, so a line cannot be changed here. Raise a Carrier or share endorsement instead."
    NothingToChange -> "There is no change to save."
    NoSuchLineOn mrc position ->
      mrcText mrc <> " has no line " <> T.pack (show (position + 1)) <> "."
    LineChangeRefused position problem ->
      "Line " <> T.pack (show (position + 1)) <> ": " <> explainLine problem

mrcText :: MrcId -> Text
mrcText = mrcIdText

explainPostBind :: PostBindError -> Text
explainPostBind err =
  case err of
    Refused block -> explainGate block
    PeriodNotBound -> "A change is raised once the policy period is Bound. Before Bound the record is edited directly."
    PeriodTakesNoEndorsement status ->
      "This policy period is " <> periodStatusLabel status <> ". It takes no new endorsement."
    UnknownEndorsementType name -> "\"" <> name <> "\" is not an endorsement type of this firm."
    DescriptionRequired -> "Describe the change."
    ReasonMissing -> "A reason is required."
    EffectiveBeforeInception _ -> "The effective date is before inception."
    EffectiveAfterExpiry _ -> "The effective date is after the expiry in force."
    NoMrcTicked -> "Tick at least one MRC the change affects."
    UnknownMrc mrc -> mrcText mrc <> " is not a bound MRC of this policy period."
    DetailDoesNotMatchType -> "The detail given does not belong to this type of endorsement."
    PartiesIncomplete gaps -> "The new party details are incomplete. " <> T.intercalate " " (map explainGap gaps)
    TivCannotBeNegative -> "The TIV in force cannot be negative."
    NewLimitMustBePositive -> "A new limit must be more than nil."
    NewAttachmentCannotBeNegative -> "A new attachment point cannot be below nil."
    PremiumAmountMustBePositive -> "An additional or return premium must be more than nil. Use nil premium for no premium."
    CancellationCannotBeAdditional -> "A cancellation carries a return premium or nil."
    EndorsementNotFound _ -> "That endorsement does not exist."
    EndorsementIsNotOpen status ->
      "This endorsement is " <> T.toLower (endorsementStatusLabel status) <> " and can no longer be changed."
    NotInStatus status ->
      "This endorsement is " <> T.toLower (endorsementStatusLabel status) <> ", which is not the stage this step needs."
    StillNeeded missing -> "Still needed: " <> T.intercalate "; " (map explainMissing missing) <> "."
    NotASignedLine _ -> "Choose from the MRC's lines in force."
    ShareMustBeAboveNilUpTo100 share -> "A share must be more than nil and at most 100%, but this one is " <> renderPercent share <> "."
    JoiningMarketMissing -> "Give the joining market."
    LineChangedTwice _ -> "A line can be changed once in one endorsement."
    ReviewerRaisedChange -> "You raised this change, so its peer review must come from another user who may give it."

explainMissing :: MissingItem -> Text
explainMissing item =
  case item of
    MissingAgreementBasis -> "agreement basis"
    MissingAgreementParty -> "at least one agreement party"
    MissingPremiumChoice -> "premium: additional, return or nil"
    MissingLimitOrAttachment -> "a new limit, attachment or slice share"
    MissingNewExpiry -> "the new expiry date"
    NewExpiryNotLater _ -> "an expiry date after the one now in force"
    MissingCarrierChange -> "a line leaving, joining or changing share"
    MissingPremiumAdjustment -> "an additional or return premium"

explainPeril :: PerilError -> Text
explainPeril err =
  case err of
    SublimitMustBePositive peril amount ->
      "A sublimit must be more than nil, but the " <> perilLabel peril <> " sublimit is " <> renderMoney amount <> ". To exclude a peril, leave it out."
    ProgrammeLimitMustBePositive limit ->
      "The programme limit must be more than nil, but it is " <> renderMoney limit <> "."
    SublimitAboveProgrammeLimit peril amount limit ->
      "The " <> perilLabel peril <> " sublimit of " <> renderMoney amount <> " is above the programme limit of "
        <> renderMoney limit
        <> ". A sublimit is a cap inside the limit, never extra limit on top of it."
    OverallAggregateMustBePositive amount ->
      "The overall policy aggregate must be more than nil, but it is " <> renderMoney amount <> ". Leave it out if the policy has none."
    OverallAggregateBelowProgrammeLimit amount limit ->
      "The overall policy aggregate of " <> renderMoney amount <> " is below the programme limit of "
        <> renderMoney limit
        <> ". A policy year cannot pay less in total than one full-limit occurrence."
    DuplicateSublimit peril basis ->
      "There are two " <> perilLabel peril <> " sublimits " <> sublimitBasisLabel basis <> ". Keep one."
    LossCannotBeNegative amount ->
      "A loss cannot be negative, but this one is " <> renderMoney amount <> "."

explainDeductible :: DeductibleError -> Text
explainDeductible err =
  case err of
    FlatDeductibleCannotBeNegative amount ->
      "A flat deductible cannot be negative, but this one is " <> renderMoney amount <> "."
    PercentageMustBeAboveNilUpTo100 percent ->
      "A percentage deductible must be above nil and no more than 100%, but this one is " <> renderPercent percent <> "."
    MinimumCannotBeNegative amount ->
      "A minimum deductible cannot be negative, but this one is " <> renderMoney amount <> "."
    MaximumCannotBeNegative amount ->
      "A maximum deductible cannot be negative, but this one is " <> renderMoney amount <> "."
    MinimumAboveMaximum floorAmount ceilingAmount ->
      "The minimum deductible of " <> renderMoney floorAmount <> " is above the maximum of " <> renderMoney ceilingAmount <> "."
    LocationNameMissing -> "A location needs a name or number."
    ValueCannotBeNegative name amount ->
      "Location " <> name <> " has a negative insured value of " <> renderMoney amount <> "."
    LossAmountCannotBeNegative name amount ->
      "Location " <> name <> " has a negative loss of " <> renderMoney amount <> "."
    DuplicateExposureLocation name -> "Location " <> name <> " appears twice on the schedule."
    DuplicateLossLocation name -> "Location " <> name <> " appears twice in the loss."
    LossAtUnknownLocation name -> "The loss is at location " <> name <> ", which is not on the schedule."
    DuplicateRuleForPeril peril -> "There are two deductible rules for " <> perilLabel peril <> ". Keep one."

explainTax :: TaxError -> Text
explainTax err =
  case err of
    StateCodeInvalid text -> "\"" <> text <> "\" is not a two-letter state code."
    StateNotInTable state ->
      "There is no surplus lines tax schedule for " <> stateCodeText state <> ". Add the state to the tax table before pricing this placement."
    TaxRateOutOfRange name rate ->
      "The rate for " <> name <> " must be between 0 and 100%, but it is " <> renderPercent rate <> "."
    TaxComponentNameMissing -> "Each tax or fee line needs a name."
    NoTaxComponents state -> "The schedule for " <> stateCodeText state <> " has no tax or fee lines."
    DuplicateTaxComponent state name ->
      "The schedule for " <> stateCodeText state <> " has two lines called " <> name <> "."
    DuplicateStateRule state day ->
      "The tax table has two schedules for " <> stateCodeText state <> " starting on " <> T.pack (show day) <> ". Keep one."
    ScheduleEndsBeforeItStarts state from to ->
      "The " <> stateCodeText state <> " schedule starting " <> T.pack (show from) <> " ends on " <> T.pack (show to) <> ", before it starts."
    NoScheduleInForce state day ->
      "There is no " <> stateCodeText state <> " surplus lines tax schedule in force on " <> T.pack (show day) <> ". Add a schedule that covers that date before pricing this placement."
    TaxableFeesCannotBeNegative amount ->
      "Taxable fees cannot be negative, but they are " <> renderMoney amount <> "."

explainQuoteInForce :: QuoteInForceError -> Text
explainQuoteInForce err =
  case err of
    InForceLayerRefused mrc inner ->
      "The layer in force on " <> mrcIdText mrc <> " is not a valid layer. " <> explainLayer inner
    NoLinesInForce mrc ->
      mrcIdText mrc <> " has no bound line in force (it may be cancelled), so there is nothing to quote."
    InForceQuoteRefused inner -> explainQuote inner

explainQuote :: QuoteError -> Text
explainQuote err =
  case err of
    QuoteHasNoMrcs -> "There is nothing placed to quote. Add at least one MRC with signed lines."
    QuoteMixedCurrencies currencies ->
      "The MRCs are in different currencies (" <> T.intercalate ", " (map currencyCode currencies)
        <> "). A quote total is shown in one currency, and nothing is converted."
    QuoteFeeNameMissing -> "Each fee needs a name."
    QuoteFeeCannotBeNegative name amount ->
      "The fee " <> name <> " cannot be negative, but it is " <> renderMoney amount <> "."
    QuoteFeeMarketNameMissing feeName ->
      "The fee " <> feeName <> " is payable to a named market, but no market name was given."
    QuoteFeeMarketNotOnQuote feeName market ->
      "The fee " <> feeName <> " is payable to " <> market <> ", but that market has no signed line on this quote."
    QuoteTaxProblem inner -> explainTax inner

explainClaim :: ClaimError -> Text
explainClaim err =
  case err of
    LayerHasNoSignedLines attachment limit ->
      "The layer " <> renderMoney limit <> " xs " <> renderMoney attachment
        <> " has no signed lines, so nobody is there to pay a claim on it."
    PolicyPeriodBackwards inception expiry ->
      "The policy period ends (" <> T.pack (show expiry) <> ") before it starts (" <> T.pack (show inception) <> ")."
    DateOfLossOutsidePolicyPeriod lossDay inception expiry ->
      "The date of loss " <> T.pack (show lossDay) <> " is outside the policy period "
        <> T.pack (show inception) <> " to " <> T.pack (show expiry) <> "."
    DeductibleRuleForOtherPeril claimPeril rulePeril ->
      "The claim is for " <> perilLabel claimPeril <> ", but the deductible rule given is for "
        <> perilLabel rulePeril <> "."
    LayerInOtherCurrency account attachment limit ->
      "The layer " <> renderMoney limit <> " xs " <> renderMoney attachment
        <> " is not in the account currency (" <> currencyCode account
        <> "). A claim is worked in one currency, and nothing is converted."
    TowerSliceOversubscribed from to total ->
      "The layers covering the slice from " <> renderMoney from <> " to " <> renderMoney to
        <> " take " <> renderPercent total <> " of the loss between them, which is more than 100%. Lower a slice share, or take a layer off that slice."
    TowerLayersOverlap lowerAttachment lowerTop upperAttachment ->
      "Two stacked layers cover the same slice: the layer from " <> renderMoney lowerAttachment <> " to "
        <> renderMoney lowerTop <> " overlaps a layer attaching at " <> renderMoney upperAttachment
        <> ". The loss would be paid twice, so the tower is refused."
    OccurrenceHasNoPerils -> "The occurrence has no peril loss in it. Add at least one peril with its damage."
    PerilAppearsTwice peril ->
      perilLabel peril <> " appears twice in the occurrence. Give each peril once, with all of its locations together."
    ClaimDeductibleProblem inner -> explainDeductible inner
    ClaimPerilProblem inner -> explainPeril inner
