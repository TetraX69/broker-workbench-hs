{-# LANGUAGE OverloadedStrings #-}

-- | Changes and endorsements to a policy period after it is Bound.
--
-- Insurance view: once a period is Bound, every change to it is recorded as
-- an endorsement to an MRC, and what was bound is never overwritten. One
-- /change/ sits at policy-period level ("increase the limit", "cancel the
-- period") and holds one /endorsement/ for each MRC it touches. Each
-- endorsement has its own reference, agreement basis, premium, peer review
-- and confirmation.
--
-- > Change        SC-000031-P02-C01
-- >   Endorsement SC-000031-P02-M01-E01
-- >   Endorsement SC-000031-P02-M02-E01
--
-- The life of one endorsement:
--
-- > Draft -> Awaiting peer review -> Awaiting agreement -> Agreed
-- >                                       \-> Declined  (insurers said no)
-- > (any open status) -> Withdrawn         (the broker pulled it)
--
-- Nothing changes on the record until an endorsement is Agreed. An edit
-- after peer review clears the review. An open or confirmed sanctions match
-- refuses confirming any endorsement agreed, a cancellation included.
--
-- Premium is typed by the user, never calculated, and an endorsement has no
-- brokerage field at all: earnings move at the MRC's own rate, unseen (see
-- "Workbench.PostBind.InForce").
--
-- Haskell view: the engine is pure. 'PostBindRecord' holds the numbers
-- already handed out, so a withdrawn endorsement keeps its number and is
-- never reused. Every action returns a new record or says why it refused.
module Workbench.PostBind
  ( -- * Types of endorsement
    EndorsementType (..)
  , endorsementTypeLabel
  , fixedEndorsementTypes
    -- * What an endorsement carries
  , AgreementBasis (..)
  , agreementBasisLabel
  , EndorsementPremium (..)
  , additionalPremium
  , returnPremium
  , EndorsementStatus (..)
  , endorsementStatusLabel
  , CancelLevel (..)
  , ChangeDetail (..)
  , ScheduleChange (..)
  , EndorsementDetail (..)
  , CarrierChange (..)
  , ShareChange (..)
  , JoiningLine (..)
  , noCarrierChange
  , EndNote (..)
  , Endorsement (..)
  , Change (..)
  , PeriodStatus (..)
  , periodStatusLabel
    -- * The record of changes
  , PostBindRecord
  , emptyPostBind
  , postBindChanges
  , findEndorsement
    -- * Raising a change
  , RaiseContext (..)
  , ChangeRequest (..)
  , raiseChange
    -- * The life of an endorsement
  , EndorsementEdit (..)
  , editEndorsement
  , MissingItem (..)
  , missingForSubmission
  , submitEndorsement
  , reviewEndorsement
  , confirmEndorsement
  , unconfirmEndorsement
  , declineEndorsement
  , withdrawEndorsement
    -- * Reading a change
  , ChangeStatus (..)
  , changeStatus
  , changeIsAgreed
  , agreedEndorsementCount
    -- * Errors
  , PostBindError (..)
  ) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Workbench.Gates
import Workbench.Identifiers
import Workbench.Money
import Workbench.Permissions
import Workbench.Sanctions

-- | What kind of change it is. The nine fixed types are the specification's
-- list. A firm can add types of its own: those record text, documents and a
-- premium, and change nothing else on the record.
data EndorsementType
  = EndorseParties
  | EndorseSchedule
  | EndorseLimits
  | EndorseExtension
  | EndorseCarrier
  | EndorsePremium
  | EndorseWording
  | EndorseCancellation
  | EndorseOther
  | EndorseFirmType Text
  deriving (Eq, Ord, Show)

-- | The name shown to the broker.
endorsementTypeLabel :: EndorsementType -> Text
endorsementTypeLabel kind =
  case kind of
    EndorseParties -> "Parties or insured details"
    EndorseSchedule -> "Schedule and values"
    EndorseLimits -> "Limit, attachment or slice share"
    EndorseExtension -> "Period extension"
    EndorseCarrier -> "Carrier or share"
    EndorsePremium -> "Premium or brokerage adjustment"
    EndorseWording -> "Wording or administrative"
    EndorseCancellation -> "Cancellation"
    EndorseOther -> "Other"
    EndorseFirmType name -> name

-- | The fixed list, in the order shown.
fixedEndorsementTypes :: [EndorsementType]
fixedEndorsementTypes =
  [ EndorseParties
  , EndorseSchedule
  , EndorseLimits
  , EndorseExtension
  , EndorseCarrier
  , EndorsePremium
  , EndorseWording
  , EndorseCancellation
  , EndorseOther
  ]

-- | Who has to agree an endorsement on the platform. The workbench records
-- one confirmation per endorsement; each insurer's agreement is tracked on
-- the platform.
data AgreementBasis
  = LeaderOnly
  | LeaderAndParties
  -- ^ The leader and the agreement parties ticked from the MRC's signed lines.
  | EveryParticipant
  deriving (Eq, Show)

-- | The name shown to the broker.
agreementBasisLabel :: AgreementBasis -> Text
agreementBasisLabel basis =
  case basis of
    LeaderOnly -> "Leader only"
    LeaderAndParties -> "Leader and agreement parties"
    EveryParticipant -> "Every participant"

-- | The premium typed on an endorsement. The workbench never suggests or
-- calculates it, and there is no brokerage beside it.
data EndorsementPremium
  = NoPremiumYet
  -- ^ Nothing chosen yet: the endorsement cannot be submitted.
  | NilPremium
  | AdditionalPremium Money
  | ReturnPremium Money
  deriving (Eq, Show)

-- | An additional premium of more than nil, to the cent.
additionalPremium :: Money -> Either PostBindError EndorsementPremium
additionalPremium amount =
  if roundToCents amount > zeroMoney
    then Right (AdditionalPremium (roundToCents amount))
    else Left PremiumAmountMustBePositive

-- | A return premium of more than nil, to the cent (typed as a positive figure).
returnPremium :: Money -> Either PostBindError EndorsementPremium
returnPremium amount =
  if roundToCents amount > zeroMoney
    then Right (ReturnPremium (roundToCents amount))
    else Left PremiumAmountMustBePositive

-- | Where an endorsement stands.
data EndorsementStatus
  = Draft
  | AwaitingPeerReview
  | AwaitingAgreement
  | Agreed
  | Declined
  | Withdrawn
  deriving (Eq, Show)

-- | The name shown to the broker.
endorsementStatusLabel :: EndorsementStatus -> Text
endorsementStatusLabel status =
  case status of
    Draft -> "Draft"
    AwaitingPeerReview -> "Awaiting peer review"
    AwaitingAgreement -> "Awaiting agreement"
    Agreed -> "Agreed"
    Declined -> "Declined"
    Withdrawn -> "Withdrawn"

-- | A cancellation of one MRC, or of the whole policy period (one
-- cancellation endorsement per MRC under a single change). Cancelling one
-- insurer's line is a Carrier or share endorsement instead.
data CancelLevel
  = CancelOneMrc
  | CancelWholePeriod
  deriving (Eq, Show)

-- | A revised schedule: the TIV in force after the change.
data ScheduleChange = ScheduleChange
  { scheduleTivInForce :: Money
  , scheduleLocationsAdded :: Int
  , scheduleLocationsRemoved :: Int
  }
  deriving (Eq, Show)

-- | What a change alters across the whole policy period (as opposed to one
-- MRC).
data ChangeDetail
  = ChangeNone
  | ChangeParties ClientParties
  -- ^ The complete party details after the change. Screening runs again.
  | ChangeSchedule ScheduleChange
  deriving (Eq, Show)

-- | A line changing share: the old line ends and a new line starts, so the
-- history of who held what, and when, is kept.
data ShareChange = ShareChange
  { shareChangeLine :: LineId
  , shareChangeNewShare :: Percent
  , shareChangeNewLineId :: LineId
  }
  deriving (Eq, Show)

-- | A market joining the MRC, under a new line reference.
data JoiningLine = JoiningLine
  { joiningMarket :: Text
  , joiningShare :: Percent
  , joiningLineId :: LineId
  }
  deriving (Eq, Show)

-- | Lines leaving, changing share and joining.
data CarrierChange = CarrierChange
  { carrierLeaving :: [LineId]
  , carrierShareChanges :: [ShareChange]
  , carrierJoining :: [JoiningLine]
  }
  deriving (Eq, Show)

-- | A carrier change with nothing in it yet.
noCarrierChange :: CarrierChange
noCarrierChange = CarrierChange [] [] []

-- | What an endorsement alters on its own MRC.
data EndorsementDetail
  = DetailNone
  | DetailLimits (Maybe Money) (Maybe Money)
  -- ^ New limit and new attachment point, either or both.
  | DetailSliceShare Percent
  -- ^ A new slice share for the layer: the share of the loss on its slice
  -- that it covers. More than 0% and at most 100%. Raised as a limit change
  -- ('EndorseLimits'), on its own.
  | DetailExtension Day
  -- ^ The new expiry date.
  | DetailCarrier CarrierChange
  deriving (Eq, Show)

-- | Why an endorsement ended without being agreed.
data EndNote = EndNote
  { endNoteBy :: UserId
  , endNoteAt :: Day
  , endNoteReason :: Text
  }
  deriving (Eq, Show)

-- | One endorsement to one MRC. There is deliberately no brokerage field.
data Endorsement = Endorsement
  { endorsementId :: EndorsementId
  , endorsementMrc :: MrcId
  , endorsementStatus :: EndorsementStatus
  , endorsementBasis :: Maybe AgreementBasis
  , endorsementAgreementParties :: [LineId]
  , endorsementPremium :: EndorsementPremium
  , endorsementDetail :: EndorsementDetail
  , endorsementReview :: Maybe PeerReview
  , endorsementConfirmation :: Maybe BoundConfirmation
  , endorsementEnded :: Maybe EndNote
  }
  deriving (Eq, Show)

-- | One change at policy-period level, with one endorsement per MRC it
-- touches.
data Change = Change
  { changeId :: ChangeId
  , changeType :: EndorsementType
  , changeDescription :: Text
  , changeReason :: Text
  , changeEffective :: Day
  , changeRaisedBy :: UserId
  , changeRaisedAt :: Day
  , changeCancelLevel :: Maybe CancelLevel
  , changeDetail :: ChangeDetail
  , changeEndorsements :: [Endorsement]
  }
  deriving (Eq, Show)

-- | The four statuses of a Bound policy period.
data PeriodStatus
  = BoundNotYetIncepted
  | InForce
  | PeriodCancelled
  | Expired
  deriving (Eq, Show)

-- | The name shown in the record header.
periodStatusLabel :: PeriodStatus -> Text
periodStatusLabel status =
  case status of
    BoundNotYetIncepted -> "Bound, not yet incepted"
    InForce -> "In force"
    PeriodCancelled -> "Cancelled"
    Expired -> "Expired"

-- | Why a post-bind action was refused.
data PostBindError
  = Refused GateBlock
  -- ^ Permission, inactive user or sanctions: the gates of "Workbench.Gates".
  | PeriodNotBound
  | PeriodTakesNoEndorsement PeriodStatus
  | UnknownEndorsementType Text
  | DescriptionRequired
  | ReasonMissing
  | EffectiveBeforeInception Day
  | EffectiveAfterExpiry Day
  | NoMrcTicked
  | UnknownMrc MrcId
  | DetailDoesNotMatchType
  | PartiesIncomplete [ScreeningGap]
  | TivCannotBeNegative
  | NewLimitMustBePositive
  | NewAttachmentCannotBeNegative
  | PremiumAmountMustBePositive
  | CancellationCannotBeAdditional
  | EndorsementNotFound EndorsementId
  | EndorsementIsNotOpen EndorsementStatus
  | NotInStatus EndorsementStatus
  -- ^ The endorsement is in this status instead of the one the action needs.
  | StillNeeded [MissingItem]
  | NotASignedLine LineId
  | ShareMustBeAboveNilUpTo100 Percent
  | JoiningMarketMissing
  | LineChangedTwice LineId
  | ReviewerRaisedChange
  deriving (Eq, Show)

-- | What the record of changes holds. The constructor is hidden so numbers
-- can only be handed out through 'raiseChange'.
data PostBindRecord = PostBindRecord
  { recordPlacement :: PlacementId
  , recordChangeSequence :: Sequence
  , recordEndorsementSequences :: Map.Map MrcId Sequence
  , recordChanges :: [Change]
  }
  deriving (Eq, Show)

-- | A policy period with no changes yet.
emptyPostBind :: PlacementId -> PostBindRecord
emptyPostBind placement =
  PostBindRecord
    { recordPlacement = placement
    , recordChangeSequence = newSequence
    , recordEndorsementSequences = Map.empty
    , recordChanges = []
    }

-- | Every change raised so far, oldest first.
postBindChanges :: PostBindRecord -> [Change]
postBindChanges = recordChanges

-- | Find an endorsement and the change it belongs to.
findEndorsement :: EndorsementId -> PostBindRecord -> Maybe (Change, Endorsement)
findEndorsement wanted record =
  case [(change, endorsement) | change <- recordChanges record, endorsement <- changeEndorsements change, endorsementId endorsement == wanted] of
    (found : _) -> Just found
    [] -> Nothing

-- ---------------------------------------------------------------------------
-- Raising a change

-- | What the period looks like when a change is raised.
data RaiseContext = RaiseContext
  { raiseToday :: Day
  , raisePeriodStatus :: Maybe PeriodStatus
  -- ^ Nothing means the period is not Bound yet.
  , raiseInception :: Day
  , raiseExpiryInForce :: Day
  , raiseBoundMrcs :: [MrcId]
  -- ^ The MRCs of the period that are bound and not cancelled.
  , raiseFirmTypes :: [Text]
  -- ^ The firm's own active endorsement types.
  }
  deriving (Eq, Show)

-- | What the user fills in to raise a change.
data ChangeRequest = ChangeRequest
  { requestType :: EndorsementType
  , requestDescription :: Text
  , requestReason :: Text
  , requestEffective :: Day
  , requestDetail :: ChangeDetail
  , requestCancelLevel :: CancelLevel
  -- ^ Only read for a cancellation.
  , requestMrcs :: [MrcId]
  -- ^ The MRCs ticked. A whole-period cancellation ignores this and takes
  -- every MRC still in force.
  }
  deriving (Eq, Show)

-- | Raise a change on a Bound policy period. Needs "Raise an endorsement".
-- It creates one Draft endorsement for each MRC affected, and hands out the
-- change and endorsement references. Nothing in force moves until an
-- endorsement is Agreed.
raiseChange :: PermissionGrid -> User -> RaiseContext -> ChangeRequest -> PostBindRecord -> Either PostBindError (Change, PostBindRecord)
raiseChange grid user context request record = do
  refuse (requirePermission grid user RaiseEndorsement)
  case raisePeriodStatus context of
    Nothing -> Left PeriodNotBound
    Just status ->
      if status == PeriodCancelled || status == Expired
        then Left (PeriodTakesNoEndorsement status)
        else Right ()
  checkTypeKnown (requestType request) (raiseFirmTypes context)
  if T.null (T.strip (requestDescription request))
    then Left DescriptionRequired
    else Right ()
  if T.null (T.strip (requestReason request))
    then Left ReasonMissing
    else Right ()
  if requestEffective request < raiseInception context
    then Left (EffectiveBeforeInception (raiseInception context))
    else Right ()
  if requestEffective request > raiseExpiryInForce context
    then Left (EffectiveAfterExpiry (raiseExpiryInForce context))
    else Right ()
  checkChangeDetail (requestType request) (requestDetail request)
  picked <- pickMrcs context request
  let (changeNumber, nextChangeSequence) = allocateNumber (recordChangeSequence record)
      newChangeId = formatChangeId (recordPlacement record) changeNumber
      (endorsements, nextEndorsementSequences) = foldl addEndorsement ([], recordEndorsementSequences record) picked
      isCancellation = requestType request == EndorseCancellation
      change =
        Change
          { changeId = newChangeId
          , changeType = requestType request
          , changeDescription = T.take 300 (T.strip (requestDescription request))
          , changeReason = T.take 300 (T.strip (requestReason request))
          , changeEffective = requestEffective request
          , changeRaisedBy = userId user
          , changeRaisedAt = raiseToday context
          , changeCancelLevel = if isCancellation then Just (requestCancelLevel request) else Nothing
          , changeDetail = requestDetail request
          , changeEndorsements = reverse endorsements
          }
      newRecord =
        record
          { recordChangeSequence = nextChangeSequence
          , recordEndorsementSequences = nextEndorsementSequences
          , recordChanges = recordChanges record ++ [change]
          }
  Right (change, newRecord)
  where
    addEndorsement :: ([Endorsement], Map.Map MrcId Sequence) -> MrcId -> ([Endorsement], Map.Map MrcId Sequence)
    addEndorsement (done, sequences) mrc =
      let current = Map.findWithDefault newSequence mrc sequences
          (number, next) = allocateNumber current
          endorsement =
            Endorsement
              { endorsementId = formatEndorsementId mrc number
              , endorsementMrc = mrc
              , endorsementStatus = Draft
              , endorsementBasis = Nothing
              , endorsementAgreementParties = []
              , endorsementPremium = NoPremiumYet
              , endorsementDetail = DetailNone
              , endorsementReview = Nothing
              , endorsementConfirmation = Nothing
              , endorsementEnded = Nothing
              }
       in (endorsement : done, Map.insert mrc next sequences)

-- | Turn a gate refusal into a post-bind refusal.
refuse :: Either GateBlock a -> Either PostBindError a
refuse result =
  case result of
    Left block -> Left (Refused block)
    Right value -> Right value

-- | A type is either on the fixed list or one of the firm's active own types.
checkTypeKnown :: EndorsementType -> [Text] -> Either PostBindError ()
checkTypeKnown kind firmTypes =
  case kind of
    EndorseFirmType name ->
      if name `elem` firmTypes
        then Right ()
        else Left (UnknownEndorsementType name)
    _ -> Right ()

-- | The change-level detail must be the sort the type asks for.
checkChangeDetail :: EndorsementType -> ChangeDetail -> Either PostBindError ()
checkChangeDetail kind detail =
  case (kind, detail) of
    (EndorseParties, ChangeParties parties) ->
      case screeningGaps parties of
        [] -> Right ()
        gaps -> Left (PartiesIncomplete gaps)
    (EndorseParties, _) -> Left DetailDoesNotMatchType
    (EndorseSchedule, ChangeSchedule schedule) ->
      if scheduleTivInForce schedule < zeroMoney
        then Left TivCannotBeNegative
        else Right ()
    (EndorseSchedule, _) -> Left DetailDoesNotMatchType
    (_, ChangeNone) -> Right ()
    _ -> Left DetailDoesNotMatchType

-- | The MRCs a change touches. A whole-period cancellation takes every MRC
-- still in force; anything else takes the ticked MRCs, each of which must be
-- a bound MRC of this period.
pickMrcs :: RaiseContext -> ChangeRequest -> Either PostBindError [MrcId]
pickMrcs context request =
  if requestType request == EndorseCancellation && requestCancelLevel request == CancelWholePeriod
    then
      if null (raiseBoundMrcs context)
        then Left NoMrcTicked
        else Right (raiseBoundMrcs context)
    else
      case requestMrcs request of
        [] -> Left NoMrcTicked
        ticked ->
          case [mrc | mrc <- ticked, mrc `notElem` raiseBoundMrcs context] of
            (stranger : _) -> Left (UnknownMrc stranger)
            [] -> Right (dedupe ticked)
  where
    dedupe :: [MrcId] -> [MrcId]
    dedupe = foldl (\kept mrc -> if mrc `elem` kept then kept else kept ++ [mrc]) []

-- ---------------------------------------------------------------------------
-- Editing an endorsement

-- | One edit to an open endorsement.
data EndorsementEdit
  = SetBasis AgreementBasis
  | TickAgreementParty LineId Bool
  | SetPremium EndorsementPremium
  | SetDetail EndorsementDetail
  deriving (Eq, Show)

-- | Is the endorsement still open to editing?
isOpenStatus :: EndorsementStatus -> Bool
isOpenStatus status = status == Draft || status == AwaitingPeerReview || status == AwaitingAgreement

-- | Apply a change to one endorsement and put it back in the record.
updateEndorsement :: EndorsementId -> (Change -> Endorsement -> Either PostBindError Endorsement) -> PostBindRecord -> Either PostBindError PostBindRecord
updateEndorsement wanted action record =
  case findEndorsement wanted record of
    Nothing -> Left (EndorsementNotFound wanted)
    Just (change, endorsement) -> do
      updated <- action change endorsement
      let replaceIn :: Endorsement -> Endorsement
          replaceIn existing = if endorsementId existing == wanted then updated else existing
          replaceChange :: Change -> Change
          replaceChange existing =
            if changeId existing == changeId change
              then existing {changeEndorsements = map replaceIn (changeEndorsements existing)}
              else existing
      Right record {recordChanges = map replaceChange (recordChanges record)}

-- | Edit an open endorsement. Needs "Raise an endorsement". The list is the
-- MRC's lines currently in force (agreement parties, leaving lines and share
-- changes are ticked from these only). An edit that really changes
-- something after the peer review clears the review: it must be given
-- again.
editEndorsement :: PermissionGrid -> User -> [LineId] -> EndorsementId -> EndorsementEdit -> PostBindRecord -> Either PostBindError PostBindRecord
editEndorsement grid user linesInForce wanted edit record = do
  refuse (requirePermission grid user RaiseEndorsement)
  updateEndorsement wanted apply record
  where
    apply :: Change -> Endorsement -> Either PostBindError Endorsement
    apply change endorsement = do
      if isOpenStatus (endorsementStatus endorsement)
        then Right ()
        else Left (EndorsementIsNotOpen (endorsementStatus endorsement))
      edited <- applyEdit change endorsement
      Right (if edited == endorsement then endorsement else clearReview edited)

    applyEdit :: Change -> Endorsement -> Either PostBindError Endorsement
    applyEdit change endorsement =
      case edit of
        SetBasis basis ->
          Right
            endorsement
              { endorsementBasis = Just basis
              , endorsementAgreementParties =
                  if basis == LeaderAndParties then endorsementAgreementParties endorsement else []
              }
        TickAgreementParty line ticked ->
          if line `notElem` linesInForce
            then Left (NotASignedLine line)
            else
              let others = filter (/= line) (endorsementAgreementParties endorsement)
               in Right endorsement {endorsementAgreementParties = if ticked then others ++ [line] else others}
        SetPremium premium ->
          case premium of
            AdditionalPremium _
              | changeType change == EndorseCancellation -> Left CancellationCannotBeAdditional
            _ -> Right endorsement {endorsementPremium = premium}
        SetDetail detail -> do
          checkEndorsementDetail (changeType change) linesInForce detail
          Right endorsement {endorsementDetail = detail}

    -- Editing after peer review clears the review and sends it back.
    clearReview :: Endorsement -> Endorsement
    clearReview endorsement =
      case endorsementReview endorsement of
        Nothing -> endorsement
        Just _ ->
          endorsement
            { endorsementReview = Nothing
            , endorsementStatus =
                if endorsementStatus endorsement == AwaitingAgreement
                  then AwaitingPeerReview
                  else endorsementStatus endorsement
            }

-- | The MRC-level detail must be the sort the type asks for, and be
-- possible given the lines in force.
checkEndorsementDetail :: EndorsementType -> [LineId] -> EndorsementDetail -> Either PostBindError ()
checkEndorsementDetail kind linesInForce detail =
  case (kind, detail) of
    (_, DetailNone) -> Right ()
    (EndorseLimits, DetailLimits newLimit newAttachment) -> do
      case newLimit of
        Just limit | limit <= zeroMoney -> Left NewLimitMustBePositive
        _ -> Right ()
      case newAttachment of
        Just attachment | attachment < zeroMoney -> Left NewAttachmentCannotBeNegative
        _ -> Right ()
    (EndorseLimits, DetailSliceShare share)
      | share > Percent 0 && share <= Percent 100 -> Right ()
      | otherwise -> Left (ShareMustBeAboveNilUpTo100 share)
    (EndorseExtension, DetailExtension _) -> Right ()
    (EndorseCarrier, DetailCarrier carrier) -> checkCarrierChange linesInForce carrier
    _ -> Left DetailDoesNotMatchType

-- | A carrier change may only touch lines in force, give each a sensible
-- share, and not touch one line twice.
checkCarrierChange :: [LineId] -> CarrierChange -> Either PostBindError ()
checkCarrierChange linesInForce carrier = do
  let changed = map shareChangeLine (carrierShareChanges carrier)
      touched = carrierLeaving carrier ++ changed
  mapM_ requireInForce touched
  mapM_ requireShare (map shareChangeNewShare (carrierShareChanges carrier) ++ map joiningShare (carrierJoining carrier))
  mapM_ requireMarket (carrierJoining carrier)
  case [line | (index, line) <- zip [0 :: Int ..] touched, line `elem` take index touched] of
    (twice : _) -> Left (LineChangedTwice twice)
    [] -> Right ()
  where
    requireInForce :: LineId -> Either PostBindError ()
    requireInForce line = if line `elem` linesInForce then Right () else Left (NotASignedLine line)

    requireShare :: Percent -> Either PostBindError ()
    requireShare share =
      if share > Percent 0 && share <= Percent 100
        then Right ()
        else Left (ShareMustBeAboveNilUpTo100 share)

    requireMarket :: JoiningLine -> Either PostBindError ()
    requireMarket joining =
      if T.null (T.strip (joiningMarket joining))
        then Left JoiningMarketMissing
        else Right ()

-- ---------------------------------------------------------------------------
-- Submitting, reviewing, confirming

-- | What an endorsement still needs before it can be submitted.
data MissingItem
  = MissingAgreementBasis
  | MissingAgreementParty
  | MissingPremiumChoice
  | MissingLimitOrAttachment
  | MissingNewExpiry
  | NewExpiryNotLater Day
  -- ^ The expiry already in force on the MRC.
  | MissingCarrierChange
  | MissingPremiumAdjustment
  deriving (Eq, Show)

-- | What is still needed, in the order the screen asks for it. The new
-- expiry is compared with the expiry now in force on the MRC.
missingForSubmission :: Change -> Endorsement -> Day -> [MissingItem]
missingForSubmission change endorsement expiryInForce =
  basisGaps ++ premiumGaps ++ detailGaps
  where
    basisGaps :: [MissingItem]
    basisGaps =
      case endorsementBasis endorsement of
        Nothing -> [MissingAgreementBasis]
        Just LeaderAndParties -> [MissingAgreementParty | null (endorsementAgreementParties endorsement)]
        Just _ -> []

    premiumGaps :: [MissingItem]
    premiumGaps =
      case endorsementPremium endorsement of
        NoPremiumYet -> [MissingPremiumChoice]
        NilPremium -> [MissingPremiumAdjustment | changeType change == EndorsePremium]
        _ -> []

    detailGaps :: [MissingItem]
    detailGaps =
      case (changeType change, endorsementDetail endorsement) of
        (EndorseLimits, DetailLimits Nothing Nothing) -> [MissingLimitOrAttachment]
        (EndorseLimits, DetailLimits _ _) -> []
        (EndorseLimits, DetailSliceShare _) -> []
        (EndorseLimits, _) -> [MissingLimitOrAttachment]
        (EndorseExtension, DetailExtension newExpiry) ->
          [NewExpiryNotLater expiryInForce | newExpiry <= expiryInForce]
        (EndorseExtension, _) -> [MissingNewExpiry]
        (EndorseCarrier, DetailCarrier carrier) ->
          [MissingCarrierChange | null (carrierLeaving carrier) && null (carrierShareChanges carrier) && null (carrierJoining carrier)]
        (EndorseCarrier, _) -> [MissingCarrierChange]
        _ -> []

-- | Submit a Draft for peer review. Needs "Raise an endorsement" and
-- everything its type asks for. A peer review task goes to roles that hold
-- "Give peer review".
submitEndorsement :: PermissionGrid -> User -> Day -> EndorsementId -> PostBindRecord -> Either PostBindError PostBindRecord
submitEndorsement grid user expiryInForce wanted record = do
  refuse (requirePermission grid user RaiseEndorsement)
  updateEndorsement wanted apply record
  where
    apply :: Change -> Endorsement -> Either PostBindError Endorsement
    apply change endorsement =
      if endorsementStatus endorsement /= Draft
        then Left (NotInStatus (endorsementStatus endorsement))
        else
          case missingForSubmission change endorsement expiryInForce of
            [] -> Right endorsement {endorsementStatus = AwaitingPeerReview}
            missing -> Left (StillNeeded missing)

-- | Give the peer review. Needs "Give peer review". The reviewer must not be
-- the user who raised the change. Moves it to Awaiting agreement.
reviewEndorsement :: PermissionGrid -> User -> Day -> EndorsementId -> PostBindRecord -> Either PostBindError PostBindRecord
reviewEndorsement grid user today wanted record = do
  refuse (requirePermission grid user GivePeerReview)
  updateEndorsement wanted apply record
  where
    apply :: Change -> Endorsement -> Either PostBindError Endorsement
    apply change endorsement =
      if endorsementStatus endorsement /= AwaitingPeerReview
        then Left (NotInStatus (endorsementStatus endorsement))
        else
          if changeRaisedBy change == userId user
            then Left ReviewerRaisedChange
            else
              Right
                endorsement
                  { endorsementStatus = AwaitingAgreement
                  , endorsementReview = Just (PeerReview (userId user) today)
                  }

-- | Confirm an endorsement agreed, on a platform. Needs "Confirm bound". It
-- must have its peer review, and an open or confirmed sanctions match
-- refuses it (cancellations included). One confirmation per endorsement,
-- whatever the agreement basis.
confirmEndorsement :: PermissionGrid -> User -> Day -> BoundPlatform -> ScreeningStatus -> EndorsementId -> PostBindRecord -> Either PostBindError PostBindRecord
confirmEndorsement grid user today platform screening wanted record = do
  refuse (requirePermission grid user ConfirmBound)
  updateEndorsement wanted apply record
  where
    apply :: Change -> Endorsement -> Either PostBindError Endorsement
    apply _ endorsement =
      if endorsementStatus endorsement /= AwaitingAgreement
        then Left (NotInStatus (endorsementStatus endorsement))
        else
          case sanctionsBlock screening of
            Just OpenMatchBlocks -> Left (Refused SanctionsMatchOpen)
            Just ConfirmedMatchBlocks -> Left (Refused SanctionsMatchConfirmed)
            Nothing ->
              Right
                endorsement
                  { endorsementStatus = Agreed
                  , endorsementConfirmation = Just (BoundConfirmation (userId user) today platform)
                  }

-- | Withdraw an agreement confirmation. Needs "Confirm bound". The
-- endorsement goes back to Awaiting agreement and the figures in force go
-- back by themselves, because they are always worked out from the Agreed
-- endorsements.
unconfirmEndorsement :: PermissionGrid -> User -> EndorsementId -> PostBindRecord -> Either PostBindError PostBindRecord
unconfirmEndorsement grid user wanted record = do
  refuse (requirePermission grid user ConfirmBound)
  updateEndorsement wanted apply record
  where
    apply :: Change -> Endorsement -> Either PostBindError Endorsement
    apply _ endorsement =
      if endorsementStatus endorsement /= Agreed
        then Left (NotInStatus (endorsementStatus endorsement))
        else Right endorsement {endorsementStatus = AwaitingAgreement, endorsementConfirmation = Nothing}

-- | Record that the insurers declined. Needs "Confirm bound" and a reason.
-- Only an endorsement that is out for agreement can be declined.
declineEndorsement :: PermissionGrid -> User -> Day -> Text -> EndorsementId -> PostBindRecord -> Either PostBindError PostBindRecord
declineEndorsement grid user today reason wanted record = do
  refuse (requirePermission grid user ConfirmBound)
  updateEndorsement wanted apply record
  where
    apply :: Change -> Endorsement -> Either PostBindError Endorsement
    apply _ endorsement =
      if endorsementStatus endorsement /= AwaitingAgreement
        then Left (NotInStatus (endorsementStatus endorsement))
        else endWith Declined user today reason endorsement

-- | The broker pulls an endorsement before it is agreed. Needs "Raise an
-- endorsement" and a reason. Its number is kept and never reused.
withdrawEndorsement :: PermissionGrid -> User -> Day -> Text -> EndorsementId -> PostBindRecord -> Either PostBindError PostBindRecord
withdrawEndorsement grid user today reason wanted record = do
  refuse (requirePermission grid user RaiseEndorsement)
  updateEndorsement wanted apply record
  where
    apply :: Change -> Endorsement -> Either PostBindError Endorsement
    apply _ endorsement =
      if isOpenStatus (endorsementStatus endorsement)
        then endWith Withdrawn user today reason endorsement
        else Left (EndorsementIsNotOpen (endorsementStatus endorsement))

-- | End an endorsement with a status and a reason (kept to 300 characters).
endWith :: EndorsementStatus -> User -> Day -> Text -> Endorsement -> Either PostBindError Endorsement
endWith status user today reason endorsement =
  let cleanReason = T.take 300 (T.strip reason)
   in if T.null cleanReason
        then Left ReasonMissing
        else Right endorsement {endorsementStatus = status, endorsementEnded = Just (EndNote (userId user) today cleanReason)}

-- ---------------------------------------------------------------------------
-- Reading a change

-- | Where a change stands, worked out from its endorsements.
data ChangeStatus
  = ChangeAgreed
  | ChangeClosed
  -- ^ Every endorsement was declined or withdrawn.
  | ChangePartAgreed [MrcId]
  -- ^ Some are Agreed. These MRCs are still outstanding.
  | ChangeOpen
  deriving (Eq, Show)

-- | A change is agreed when every endorsement under it is Agreed.
changeIsAgreed :: Change -> Bool
changeIsAgreed change =
  not (null (changeEndorsements change))
    && all (\endorsement -> endorsementStatus endorsement == Agreed) (changeEndorsements change)

-- | Read a change's status.
changeStatus :: Change -> ChangeStatus
changeStatus change
  | changeIsAgreed change = ChangeAgreed
  | null live = ChangeClosed
  | not (null agreed) = ChangePartAgreed (map endorsementMrc outstanding)
  | otherwise = ChangeOpen
  where
    endorsements :: [Endorsement]
    endorsements = changeEndorsements change

    live :: [Endorsement]
    live = [e | e <- endorsements, endorsementStatus e /= Declined, endorsementStatus e /= Withdrawn]

    agreed :: [Endorsement]
    agreed = [e | e <- endorsements, endorsementStatus e == Agreed]

    outstanding :: [Endorsement]
    outstanding = [e | e <- endorsements, endorsementStatus e /= Agreed]

-- | How many endorsements are Agreed (the "changed since bound" marker).
agreedEndorsementCount :: [Change] -> Int
agreedEndorsementCount changes =
  length [e | change <- changes, e <- changeEndorsements change, endorsementStatus e == Agreed]

