{-# LANGUAGE OverloadedStrings #-}

-- | The gates a placement passes through: stage moves, Mark grid Final,
-- peer review, MRC creation and Bound confirmation.
--
-- Insurance view, in the order a placement lives it:
--
-- 1. __Stages.__ Initiation, Client Intake, Placement Structure, Marketing,
--    Quoting, Firm Order, Bound. You may move forward only when the work of
--    the stage is done, and back one stage at a time, never while the grid
--    is Final or a Bound confirmation stands. Firm Order has no "next"
--    button: the placement becomes Bound when every MRC with signed lines
--    has a Bound confirmation.
-- 2. __Mark grid Final.__ The signed lines become the placement of record.
--    It is refused while an order is above the capacity secured, an MRC
--    with an order is not signed to it, one layer group's orders total
--    more than 100%, or a sanctions match is open or confirmed. (A signed
--    share above the written share, the fifth reason in the specification,
--    cannot arise: "Workbench.Line" makes it impossible to build.) A
--    difference between sections and the MRC premium never blocks Final.
-- 3. __Peer review.__ Given once per placement by someone who holds "Give
--    peer review" and who did not send an MRC for creation. The reverse
--    holds too: the reviewer cannot afterwards send an MRC.
-- 4. __Bound confirmation.__ Per MRC, only once the grid is Final and the
--    peer review is given, and not while sanctions block.
-- 5. __A change after Final__ (spec 5.9). The only way to edit, add or
--    replace a line on a Final grid. It needs "Mark a grid Final" and a
--    reason, makes no endorsement and no premium, withdraws nothing, and
--    needs no new peer review. An MRC that already has a Bound confirmation
--    is changed by an endorsement instead (spec 16.7, point 5).
--
-- Haskell view: every gate returns @Either GateBlock ...@. A 'GateBlock'
-- says exactly why the door is shut, so the screen can show the reason.
module Workbench.Gates
  ( -- * Stages
    Stage (..)
  , stageLabel
  , PlacementFacts (..)
  , advanceStage
  , moveBackStage
    -- * Mark grid Final
  , GridMrc (..)
  , finalBlocks
  , markGridFinal
  , reopenGrid
    -- * Peer review and MRC creation
  , PeerReview (..)
  , MrcSent (..)
  , givePeerReview
  , sendMrcForCreation
    -- * Bound confirmation
  , BoundPlatform (..)
  , BoundConfirmation (..)
  , MrcBinding (..)
  , BindContext (..)
  , confirmBound
  , confirmAllBound
  , withdrawBound
  , BindingStatus (..)
  , bindingStatus
  , boundConfirmationCount
  , stageAfterBinding
    -- * A change after Final
  , LineEdit (..)
  , LineChange (..)
  , ChangeCondition (..)
  , ChangeContext (..)
  , ChangedAfterFinal (..)
  , ChangeEntry (..)
  , LineChangeRecord (..)
  , ChangedMrc (..)
  , changeWarning
  , changeLinesAfterFinal
  , FlagClearanceRecord (..)
  , ClearedMrc (..)
  , clearChangedAfterFinalFlag
    -- * Why a gate is shut
  , GateBlock (..)
  , requirePermission
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Permissions
import Workbench.Sanctions
import Workbench.Signing

-- | Why a gate refused. Each case carries what the screen needs to explain.
data GateBlock
  = NotPermitted Action Role
  | UserNotActive
  | ScreeningNotDone
  | NoLayerYet
  | NoWrittenLineYet
  | StageHasNoButton Stage
  | AlreadyAtFirstStage
  | BoundConfirmationStands
  | GridIsFinal
  | GridNotFinal
  | OrderAboveCapacityOn MrcId Percent Percent Percent
  -- ^ The MRC, its order, the capacity secured, and the indication-only
  -- share that does not count.
  | NotSignedToOrderOn MrcId Percent Percent
  -- ^ The MRC, its order, and what is signed.
  | GroupOrdersAbove100 LayerGroupKey Percent
  -- ^ The layer group and its orders in total.
  | SanctionsNotScreened
  | SanctionsMatchOpen
  | SanctionsMatchConfirmed
  | NothingSigned
  | PeerReviewAlreadyGiven
  | ReviewerSentMrcs [MrcId]
  | MrcSenderIsTheReviewer
  | PeerReviewMissing
  | NothingSignedOn MrcId
  | ChangeNeedsReason
  | MrcBoundUseEndorsement MrcId
  -- ^ The MRC has a Bound confirmation, so a line change is an endorsement.
  | NothingToChange
  | NoSuchLineOn MrcId Int
  | LineChangeRefused Int LineError
  -- ^ The line (its position on the MRC) and why the change was refused.
  | ClearNeedsReviewNote
  -- ^ Clearing the "Changed after Final" flag needs a review note.
  | CannotClearOwnChange UserId
  -- ^ The user who made the change cannot clear its flag.
  | ClearBlockedNotSignedToOrder MrcId OrderCheck
  -- ^ The MRC is not signed to its order, so the flag stays until the lines
  -- are put right.
  deriving (Eq, Show)

-- | Check that a user holds an action. Inactive users hold nothing.
requirePermission :: PermissionGrid -> User -> Action -> Either GateBlock ()
requirePermission grid user action =
  if not (userIsActive user)
    then Left UserNotActive
    else
      if userMay grid user action
        then Right ()
        else Left (NotPermitted action (userRole user))

-- ---------------------------------------------------------------------------
-- Stages

-- | The seven stages of a placement, in order.
data Stage
  = Initiation
  | ClientIntake
  | PlacementStructure
  | Marketing
  | Quoting
  | FirmOrder
  | Bound
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name shown on the stage bar.
stageLabel :: Stage -> Text
stageLabel stage =
  case stage of
    Initiation -> "Initiation"
    ClientIntake -> "Client Intake"
    PlacementStructure -> "Placement Structure"
    Marketing -> "Marketing"
    Quoting -> "Quoting"
    FirmOrder -> "Firm Order"
    Bound -> "Bound"

-- | What the stage gates need to know about the placement.
data PlacementFacts = PlacementFacts
  { factsScreening :: ScreeningStatus
  , factsLayerCount :: Int
  -- ^ Layers on the grid of record.
  , factsWrittenLineCount :: Int
  -- ^ Written lines (with a written share above nil).
  , factsGridFinal :: Bool
  , factsBoundConfirmations :: Int
  -- ^ Bound confirmations currently standing.
  }
  deriving (Eq, Show)

-- | Move forward one stage. Needs "Advance a stage". The conditions are
-- on leaving a stage:
--
-- * Client Intake: sanctions screening has run (an open match does not
--   stop the stage).
-- * Placement Structure: at least one layer.
-- * Marketing: at least one written line.
-- * Firm Order and Bound have no button: Bound follows the Bound
--   confirmations ('stageAfterBinding').
advanceStage :: PermissionGrid -> User -> PlacementFacts -> Stage -> Either GateBlock Stage
advanceStage grid user facts stage = do
  requirePermission grid user AdvanceStage
  case stage of
    Initiation -> Right ClientIntake
    ClientIntake ->
      if factsScreening facts == NotScreened
        then Left ScreeningNotDone
        else Right PlacementStructure
    PlacementStructure ->
      if factsLayerCount facts < 1
        then Left NoLayerYet
        else Right Marketing
    Marketing ->
      if factsWrittenLineCount facts < 1
        then Left NoWrittenLineYet
        else Right Quoting
    Quoting -> Right FirmOrder
    FirmOrder -> Left (StageHasNoButton FirmOrder)
    Bound -> Left (StageHasNoButton Bound)

-- | Move back exactly one stage. Needs "Advance a stage". Refused while a
-- Bound confirmation stands (withdraw it first) and while the grid of
-- record is Final (reopen it first).
moveBackStage :: PermissionGrid -> User -> PlacementFacts -> Stage -> Either GateBlock Stage
moveBackStage grid user facts stage = do
  requirePermission grid user AdvanceStage
  if stage == minBound
    then Left AlreadyAtFirstStage
    else
      if factsBoundConfirmations facts > 0
        then Left BoundConfirmationStands
        else
          if factsGridFinal facts
            then Left GridIsFinal
            else Right (pred stage)

-- ---------------------------------------------------------------------------
-- Mark grid Final

-- | One MRC as the Final gate sees it: its layer, the order the broker
-- typed (if any), and its market lines.
data GridMrc = GridMrc
  { gridMrcId :: MrcId
  , gridMrcLayer :: Layer
  , gridMrcOrder :: Maybe Percent
  , gridMrcLines :: [Line]
  }

-- | Every reason the grid cannot be marked Final yet. Sanctions screening
-- must have been run: a placement that has not been screened is blocked, as
-- are an open match and a confirmed match. Only "no match" and a match
-- Compliance has cleared let the grid through.
--
-- Every reason the grid cannot be marked Final yet, so the Signing panel
-- can list them all. An empty list means the gate is open (it says nothing
-- about permission; see 'markGridFinal').
finalBlocks :: Day -> ScreeningStatus -> [GridMrc] -> [GateBlock]
finalBlocks today screening mrcs =
  concatMap orderBlock mrcs
    ++ concatMap groupBlock (groupByLayerGroup gridMrcLayer mrcs)
    ++ sanctionBlocks
    ++ [NothingSigned | not (any hasSignedLines mrcs)]
  where
    -- An MRC with an order must be signed to it, and the order must not
    -- exceed what has been secured. The workbench never changes the order.
    orderBlock :: GridMrc -> [GateBlock]
    orderBlock mrc =
      case gridMrcOrder mrc of
        Nothing -> []
        Just order ->
          case checkSignedToOrder today order (gridMrcLines mrc) of
            SignedToOrder -> []
            NotSignedToOrder signed -> [NotSignedToOrderOn (gridMrcId mrc) order signed]
            OrderAboveCapacity capacity indications ->
              [OrderAboveCapacityOn (gridMrcId mrc) order capacity indications]

    -- Orders on competing MRCs of one layer group must not total over 100%.
    groupBlock :: (LayerGroupKey, [GridMrc]) -> [GateBlock]
    groupBlock (key, members) =
      let total = sumPercent [order | Just order <- map gridMrcOrder members]
       in [GroupOrdersAbove100 key total | total > Percent 100]

    sanctionBlocks :: [GateBlock]
    sanctionBlocks =
      [SanctionsNotScreened | screening == NotScreened]
        ++ case sanctionsBlock screening of
          Just OpenMatchBlocks -> [SanctionsMatchOpen]
          Just ConfirmedMatchBlocks -> [SanctionsMatchConfirmed]
          Nothing -> []

    hasSignedLines :: GridMrc -> Bool
    hasSignedLines mrc = signedTotal (gridMrcLines mrc) > Percent 0

-- | Mark the grid Final. Needs "Mark a grid Final", and every reason in
-- 'finalBlocks' must be clear. The Left case lists every reason found.
markGridFinal :: PermissionGrid -> User -> Day -> ScreeningStatus -> [GridMrc] -> Either [GateBlock] ()
markGridFinal grid user today screening mrcs =
  case requirePermission grid user MarkGridFinal of
    Left block -> Left [block]
    Right () ->
      case finalBlocks today screening mrcs of
        [] -> Right ()
        blocks -> Left blocks

-- | Reopen a Final grid. Needs "Mark a grid Final". Refused while a Bound
-- confirmation stands: withdraw it first.
reopenGrid :: PermissionGrid -> User -> PlacementFacts -> Either GateBlock ()
reopenGrid grid user facts = do
  requirePermission grid user MarkGridFinal
  if not (factsGridFinal facts)
    then Left GridNotFinal
    else
      if factsBoundConfirmations facts > 0
        then Left BoundConfirmationStands
        else Right ()

-- ---------------------------------------------------------------------------
-- Peer review and MRC creation

-- | The peer review: given once, with who and when.
data PeerReview = PeerReview
  { peerReviewBy :: UserId
  , peerReviewAt :: Day
  }
  deriving (Eq, Show)

-- | The record that an MRC was sent for creation.
data MrcSent = MrcSent
  { mrcSentMrc :: MrcId
  , mrcSentBy :: UserId
  , mrcSentAt :: Day
  , mrcSentVia :: Text
  -- ^ The creation method, such as "MRC Builder".
  }
  deriving (Eq, Show)

-- | Give the peer review. Needs "Give peer review". Only once per
-- placement. The reviewer must not have sent any MRC on the placement for
-- creation; the refusal names those MRCs. Who typed the layer or the Lead
-- line is irrelevant, and a review may come before any MRC is sent.
givePeerReview :: PermissionGrid -> User -> Day -> [MrcSent] -> Maybe PeerReview -> Either GateBlock PeerReview
givePeerReview grid user today sent existing = do
  requirePermission grid user GivePeerReview
  case existing of
    Just _ -> Left PeerReviewAlreadyGiven
    Nothing -> do
      let mine = [mrcSentMrc record | record <- sent, mrcSentBy record == userId user]
      if null mine
        then Right (PeerReview (userId user) today)
        else Left (ReviewerSentMrcs mine)

-- | Send an MRC to a creation method. Needs "Create an MRC", which a
-- Broker can never hold. The person who gave the peer review cannot send
-- one afterwards. Sending the same MRC again replaces the earlier record.
sendMrcForCreation :: PermissionGrid -> User -> Day -> Text -> MrcId -> Maybe PeerReview -> [MrcSent] -> Either GateBlock [MrcSent]
sendMrcForCreation grid user today method mrc review sent = do
  requirePermission grid user CreateMrc
  case review of
    Just given
      | peerReviewBy given == userId user -> Left MrcSenderIsTheReviewer
    _ -> do
      let others = [record | record <- sent, mrcSentMrc record /= mrc]
      Right (others ++ [MrcSent mrc (userId user) today method])

-- ---------------------------------------------------------------------------
-- Bound confirmation

-- | The e-placement platform the binding was confirmed on.
data BoundPlatform
  = PlatformPPL
  | PlatformWhitespace
  | PlatformOther
  deriving (Eq, Show)

-- | A manual Bound confirmation on one MRC.
data BoundConfirmation = BoundConfirmation
  { boundBy :: UserId
  , boundAt :: Day
  , boundPlatform :: BoundPlatform
  }
  deriving (Eq, Show)

-- | One MRC as the binding step sees it.
data MrcBinding = MrcBinding
  { mrcBindingId :: MrcId
  , mrcBindingSigned :: Percent
  -- ^ The MRC's signed total. An MRC with nothing signed (an indication,
  -- say) cannot be bound.
  , mrcBindingConfirmation :: Maybe BoundConfirmation
  }
  deriving (Eq, Show)

-- | What must be true of the whole placement before any MRC is bound.
data BindContext = BindContext
  { bindGridFinal :: Bool
  , bindPeerReview :: Maybe PeerReview
  , bindScreening :: ScreeningStatus
  }
  deriving (Eq, Show)

-- | The placement-level conditions for binding, in the order a broker
-- meets them: the grid is Final, the peer review is given, sanctions
-- screening has been run, and it is not blocking. An unscreened placement
-- cannot be confirmed bound any more than it can be marked Final.
bindContextBlock :: BindContext -> Maybe GateBlock
bindContextBlock context
  | not (bindGridFinal context) = Just GridNotFinal
  | bindPeerReview context == Nothing = Just PeerReviewMissing
  | bindScreening context == NotScreened = Just SanctionsNotScreened
  | otherwise =
      case sanctionsBlock (bindScreening context) of
        Just OpenMatchBlocks -> Just SanctionsMatchOpen
        Just ConfirmedMatchBlocks -> Just SanctionsMatchConfirmed
        Nothing -> Nothing

-- | Confirm one MRC bound, manually, on a platform. Needs "Confirm bound".
confirmBound :: PermissionGrid -> User -> Day -> BoundPlatform -> BindContext -> MrcBinding -> Either GateBlock MrcBinding
confirmBound grid user today platform context binding = do
  requirePermission grid user ConfirmBound
  case bindContextBlock context of
    Just block -> Left block
    Nothing ->
      if mrcBindingSigned binding <= Percent 0
        then Left (NothingSignedOn (mrcBindingId binding))
        else Right binding {mrcBindingConfirmation = Just (BoundConfirmation (userId user) today platform)}

-- | "Confirm all bound": every MRC with signed lines that is not yet
-- confirmed gets the same platform. MRCs with nothing signed are left
-- alone, and already confirmed MRCs keep their original confirmation.
confirmAllBound :: PermissionGrid -> User -> Day -> BoundPlatform -> BindContext -> [MrcBinding] -> Either GateBlock [MrcBinding]
confirmAllBound grid user today platform context bindings = do
  requirePermission grid user ConfirmBound
  case bindContextBlock context of
    Just block -> Left block
    Nothing -> Right (map confirmIfOpen bindings)
  where
    confirmIfOpen :: MrcBinding -> MrcBinding
    confirmIfOpen binding =
      case mrcBindingConfirmation binding of
        Just _ -> binding
        Nothing ->
          if mrcBindingSigned binding > Percent 0
            then binding {mrcBindingConfirmation = Just (BoundConfirmation (userId user) today platform)}
            else binding

-- | Withdraw a Bound confirmation. Needs "Confirm bound".
withdrawBound :: PermissionGrid -> User -> MrcBinding -> Either GateBlock MrcBinding
withdrawBound grid user binding = do
  requirePermission grid user ConfirmBound
  Right binding {mrcBindingConfirmation = Nothing}

-- | How far binding has got.
data BindingStatus
  = NothingToBind
  | NoneBound
  | PartlyBound Int Int
  -- ^ Confirmed, and in all.
  | AllBound
  deriving (Eq, Show)

-- | Only MRCs with signed lines count towards binding.
bindingStatus :: [MrcBinding] -> BindingStatus
bindingStatus bindings =
  let bindable = [b | b <- bindings, mrcBindingSigned b > Percent 0]
      confirmed = [b | b <- bindable, mrcBindingConfirmation b /= Nothing]
   in if null bindable
        then NothingToBind
        else
          if null confirmed
            then NoneBound
            else
              if length confirmed == length bindable
                then AllBound
                else PartlyBound (length confirmed) (length bindable)

-- | How many Bound confirmations currently stand (used by the move-back
-- and reopen gates).
boundConfirmationCount :: [MrcBinding] -> Int
boundConfirmationCount bindings =
  length [b | b <- bindings, mrcBindingConfirmation b /= Nothing]

-- | The stage that follows the confirmations. At Firm Order or Bound, the
-- placement is Bound exactly when every MRC with signed lines is
-- confirmed, and falls back to Firm Order if one confirmation is
-- withdrawn. Earlier stages are not affected.
stageAfterBinding :: BindingStatus -> Stage -> Stage
stageAfterBinding status stage =
  if stage == FirmOrder || stage == Bound
    then
      case status of
        AllBound -> Bound
        _ -> FirmOrder
    else stage

-- ---------------------------------------------------------------------------
-- A change after Final (spec 5.9)

-- | One edit to a line.
data LineEdit
  = EditWritten Percent
  | EditSigned Percent
  -- ^ A signed share typed by hand.
  | EditFirmness Firmness
  | MarkNotTakenUp
  -- ^ The carrier gets no firm order: NTU. Its signed share is cleared.
  | ConfirmFirm Text
  -- ^ Take an indication back to firm, with the note that says the insurer agreed.
  | EditValidUntil (Maybe Day)
  deriving (Eq, Show)

-- | One change in an edit session on an MRC. A line is named by its position
-- on the MRC, counting from 0.
data LineChange
  = EditLine Int LineEdit
  | AddLine Line
  -- ^ A new line, built and signed as the broker wants it.
  | ReplaceLine Int Line
  -- ^ The line at this position leaves (it becomes Replaced) and the new
  -- carrier's line is added.
  | InsurerReply Int ApiInsurerReply
  -- ^ The insurer's new reply on an API line (spec 5.14.3 point 4).
  | InsurerDecline Int (Maybe Text)
  -- ^ The insurer declines an API line, with its reason if it gave one.
  deriving (Eq, Show)

-- | What the warning dialog tells the user before the save.
data ChangeCondition
  = GridMarkedFinal
  | InceptionInPast Day
  deriving (Eq, Show)

-- | The placement as the change sees it.
data ChangeContext = ChangeContext
  { changeContextToday :: Day
  , changeContextInception :: Day
  , changeContextGridFinal :: Bool
  , changeContextMrc :: GridMrc
  , changeContextBound :: Maybe BoundConfirmation
  -- ^ The MRC's Bound confirmation, if it has one.
  }

-- | The flag the MRC carries after the change: "Changed after Final", with
-- who, when and why. It stays until the user clears it.
data ChangedAfterFinal = ChangedAfterFinal
  { changedFlagBy :: UserId
  , changedFlagOn :: Day
  , changedFlagReason :: Text
  }
  deriving (Eq, Show)

-- | What happened to each line in the session.
data ChangeEntry
  = LineEdited Int
  | LineAdded Int
  -- ^ The position of the new line.
  | LineReplaced Int Int Day
  -- ^ The position of the line that left, the position of the new line, and
  -- the date the line was replaced.
  | LineReplyApplied Int [ReplyEffect]
  -- ^ An insurer's reply: the position, and what it did to a signed share.
  | LineDeclinedByInsurer Int
  deriving (Eq, Show)

-- | The log row for one edit session: the `line_change_after_final` record.
data LineChangeRecord = LineChangeRecord
  { lineChangeMrc :: MrcId
  , lineChangeBy :: UserId
  , lineChangeOn :: Day
  , lineChangeReason :: Text
  , lineChangeConditions :: [ChangeCondition]
  , lineChangeEntries :: [ChangeEntry]
  }
  deriving (Eq, Show)

-- | The MRC after the change.
data ChangedMrc = ChangedMrc
  { changedMrcLines :: [Line]
  -- ^ Replaced lines stay, marked Replaced; new lines come at the end.
  , changedMrcFlag :: ChangedAfterFinal
  , changedMrcRecord :: LineChangeRecord
  , changedMrcOrderCheck :: Maybe OrderCheck
  -- ^ The signing check again (nothing when the MRC has no order). When it
  -- is not 'SignedToOrder' the Signing panel tells the user, and the flag
  -- stays until they put it right.
  }
  deriving (Eq, Show)

-- | What the warning dialog lists before the save: the grid is Final, and
-- inception is in the past, when they apply.
changeWarning :: ChangeContext -> [ChangeCondition]
changeWarning context =
  [GridMarkedFinal | changeContextGridFinal context]
    ++ [InceptionInPast (changeContextInception context) | changeContextInception context < changeContextToday context]

-- | Change the lines of one MRC on a Final grid, in one edit session with
-- one reason. Needs "Mark a grid Final". Refused when the grid is not Final
-- (edit the line normally), when the MRC has a Bound confirmation (raise a
-- Carrier or share endorsement), when no reason is given, or when a change
-- breaks a line rule (a signed share above the written share, a written
-- share below the signed share, a line that is no longer active).
--
-- It makes no endorsement and no premium, withdraws neither the Final mark
-- nor any Bound confirmation, and needs no new peer review.
changeLinesAfterFinal ::
  PermissionGrid ->
  User ->
  ChangeContext ->
  Text ->
  [LineChange] ->
  Either GateBlock ChangedMrc
changeLinesAfterFinal grid user context reason changes = do
  requirePermission grid user MarkGridFinal
  if not (changeContextGridFinal context)
    then Left GridNotFinal
    else Right ()
  case changeContextBound context of
    Just _ -> Left (MrcBoundUseEndorsement mrcId)
    Nothing -> Right ()
  if T.null (T.strip reason)
    then Left ChangeNeedsReason
    else Right ()
  if null changes
    then Left NothingToChange
    else Right ()
  (newLines, entries) <- applyChanges today mrcId changes (gridMrcLines mrc) []
  pure
    ChangedMrc
      { changedMrcLines = newLines
      , changedMrcFlag =
          ChangedAfterFinal {changedFlagBy = userId user, changedFlagOn = today, changedFlagReason = T.strip reason}
      , changedMrcRecord =
          LineChangeRecord
            { lineChangeMrc = mrcId
            , lineChangeBy = userId user
            , lineChangeOn = today
            , lineChangeReason = T.strip reason
            , lineChangeConditions = changeWarning context
            , lineChangeEntries = entries
            }
      , changedMrcOrderCheck =
          case gridMrcOrder mrc of
            Just order -> Just (checkSignedToOrder today order newLines)
            Nothing -> Nothing
      }
  where
    mrc :: GridMrc
    mrc = changeContextMrc context

    mrcId :: MrcId
    mrcId = gridMrcId mrc

    today :: Day
    today = changeContextToday context

-- | The audit row for clearing the flag: who cleared it, when, why, and
-- which flag it was.
data FlagClearanceRecord = FlagClearanceRecord
  { flagClearanceMrc :: MrcId
  , flagClearedBy :: UserId
  , flagClearedOn :: Day
  , flagClearanceNote :: Text
  -- ^ The reviewer's note, trimmed.
  , flagClearedFlag :: ChangedAfterFinal
  -- ^ The flag that was cleared: who changed the lines, when, and why.
  }
  deriving (Eq, Show)

-- | The MRC after the flag is cleared.
data ClearedMrc = ClearedMrc
  { clearedMrcFlag :: Maybe ChangedAfterFinal
  -- ^ Always 'Nothing': the MRC no longer carries the flag.
  , clearedMrcRecord :: FlagClearanceRecord
  }
  deriving (Eq, Show)

-- | A second pair of eyes clears the "Changed after Final" flag.
--
-- Insurance view: a line was changed after the grid went Final. The flag
-- stays on the MRC until someone other than the person who made the change
-- has looked at it and written down why it is in order. The reviewer needs
-- "Mark a grid Final", the same authority the change needed. The flag cannot
-- be cleared while the MRC is not signed to its order: put the line shares
-- right first. An MRC with no order has nothing to check.
--
-- Haskell view: it returns the audit record with the cleared state. The day
-- is the clearance date; the engine keeps dates, not clock times.
clearChangedAfterFinalFlag ::
  PermissionGrid ->
  User ->
  Day ->
  GridMrc ->
  ChangedAfterFinal ->
  Text ->
  Either GateBlock ClearedMrc
clearChangedAfterFinalFlag grid user today mrc flag note = do
  requirePermission grid user MarkGridFinal
  if T.null (T.strip note)
    then Left ClearNeedsReviewNote
    else Right ()
  if userId user == changedFlagBy flag
    then Left (CannotClearOwnChange (userId user))
    else Right ()
  case gridMrcOrder mrc of
    Nothing -> Right ()
    Just order ->
      case checkSignedToOrder today order (gridMrcLines mrc) of
        SignedToOrder -> Right ()
        problem -> Left (ClearBlockedNotSignedToOrder (gridMrcId mrc) problem)
  pure
    ClearedMrc
      { clearedMrcFlag = Nothing
      , clearedMrcRecord =
          FlagClearanceRecord
            { flagClearanceMrc = gridMrcId mrc
            , flagClearedBy = userId user
            , flagClearedOn = today
            , flagClearanceNote = T.strip note
            , flagClearedFlag = flag
            }
      }

-- | Apply the changes of the session one after another.
applyChanges :: Day -> MrcId -> [LineChange] -> [Line] -> [ChangeEntry] -> Either GateBlock ([Line], [ChangeEntry])
applyChanges _ _ [] marketLines entries = Right (marketLines, reverse entries)
applyChanges today mrcId (change : rest) marketLines entries =
  case change of
    EditLine position edit -> do
      line <- lineAt mrcId position marketLines
      edited <- refuseWith position (applyEdit today edit line)
      applyChanges today mrcId rest (replaceAt position edited marketLines) (LineEdited position : entries)
    AddLine newLine -> do
      let newPosition = length marketLines
      applyChanges today mrcId rest (marketLines ++ [newLine]) (LineAdded newPosition : entries)
    InsurerReply position reply -> do
      line <- lineAt mrcId position marketLines
      result <- refuseWith position (applyApiInsurerReply reply line)
      applyChanges today mrcId rest (replaceAt position (replyResultLine result) marketLines) (LineReplyApplied position (replyResultEffects result) : entries)
    InsurerDecline position reason -> do
      line <- lineAt mrcId position marketLines
      declined <- refuseWith position (recordApiDecline reason line)
      applyChanges today mrcId rest (replaceAt position declined marketLines) (LineDeclinedByInsurer position : entries)
    ReplaceLine position newLine -> do
      oldLine <- lineAt mrcId position marketLines
      if isActiveLine oldLine
        then Right ()
        else Left (LineChangeRefused position (LineIsNotActive (lineStatus oldLine)))
      let newPosition = length marketLines
      let withReplaced = replaceAt position (markReplaced oldLine) marketLines
      applyChanges today mrcId rest (withReplaced ++ [newLine]) (LineReplaced position newPosition today : entries)

-- | The line at a position on the MRC.
lineAt :: MrcId -> Int -> [Line] -> Either GateBlock Line
lineAt mrcId position marketLines =
  if position < 0 || position >= length marketLines
    then Left (NoSuchLineOn mrcId position)
    else Right (marketLines !! position)

-- | Put a line back at its position.
replaceAt :: Int -> Line -> [Line] -> [Line]
replaceAt position newLine marketLines =
  [if index == position then newLine else line | (index, line) <- zip [0 ..] marketLines]

-- | One edit, using the same rules as an edit before Final.
applyEdit :: Day -> LineEdit -> Line -> Either LineError Line
applyEdit today edit line =
  case edit of
    EditWritten share -> setWritten share line
    EditSigned share -> signByHand today share line
    EditFirmness firmness -> setFirmness firmness line
    MarkNotTakenUp ->
      if isActiveLine line
        then Right (markNotTakenUp line)
        else Left (LineIsNotActive (lineStatus line))
    ConfirmFirm note -> confirmFirm note line
    EditValidUntil validUntil -> setValidUntil validUntil line

-- | Name the line in a refusal.
refuseWith :: Int -> Either LineError a -> Either GateBlock a
refuseWith position result =
  case result of
    Right value -> Right value
    Left problem -> Left (LineChangeRefused position problem)
