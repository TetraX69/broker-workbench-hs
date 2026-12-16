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
    -- * Why a gate is shut
  , GateBlock (..)
  , requirePermission
  ) where

import Data.Text (Text)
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
  | SanctionsMatchOpen
  | SanctionsMatchConfirmed
  | NothingSigned
  | PeerReviewAlreadyGiven
  | ReviewerSentMrcs [MrcId]
  | MrcSenderIsTheReviewer
  | PeerReviewMissing
  | NothingSignedOn MrcId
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

-- | Every reason the grid cannot be marked Final yet, so the Signing panel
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
      case sanctionsBlock screening of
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
-- meets them: the grid is Final, the peer review is given, sanctions are
-- not blocking.
bindContextBlock :: BindContext -> Maybe GateBlock
bindContextBlock context
  | not (bindGridFinal context) = Just GridNotFinal
  | bindPeerReview context == Nothing = Just PeerReviewMissing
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
