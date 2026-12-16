{-# LANGUAGE OverloadedStrings #-}

-- | Who may do what on a placement: roles, actions, users and task scope.
--
-- Insurance view: a placement passes through several hands. A broker builds
-- it, an account executive or manager may send the MRC for creation, a
-- second person gives the peer review, and Compliance (and only Compliance)
-- decides a sanctions match. This module is the single place that answers
-- "may this person do that?". Every other rule asks here instead of
-- looking at a role name.
--
-- Two things are fixed whatever an Admin sets:
--
-- * A Broker can never create an MRC (the one locked cell of the grid).
-- * Only an active Admin can change the grid, and the last active Admin
--   can never be switched off.
--
-- Haskell view: a 'PermissionGrid' is a table from each 'Action' to the set
-- of 'Role's that hold it. Its constructor is hidden, so the only way to
-- change it is 'setPermission', which enforces the two rules above.
module Workbench.Permissions
  ( -- * Roles and actions
    Role (..)
  , roleLabel
  , allRoles
  , Action (..)
  , actionLabel
  , allActions
    -- * Users
  , UserId (..)
  , User (..)
  , deactivateUser
    -- * The permission grid
  , PermissionGrid
  , defaultPermissions
  , roleMay
  , userMay
  , lockedCellReason
  , setPermission
    -- * Task scope
  , TaskKind (..)
  , taskKindLabel
  , TaskScope
  , defaultTaskScope
  , setTaskTick
  , userMayHoldTask
  , assignableUsers
  , checkAssignment
  , needsReassigning
    -- * Errors
  , PermissionError (..)
  ) where

import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)

-- | The five roles. A user holds exactly one.
data Role
  = Broker
  | AccountExecutive
  | AccountManager
  | Compliance
  | ReadOnly
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name shown on the Admin panel.
roleLabel :: Role -> Text
roleLabel role =
  case role of
    Broker -> "Broker"
    AccountExecutive -> "Account Executive"
    AccountManager -> "Account Manager"
    Compliance -> "Compliance"
    ReadOnly -> "Read only"

-- | Every role, in the order of the Admin panel.
allRoles :: [Role]
allRoles = [minBound .. maxBound]

-- | The nine things a role can be allowed to do.
data Action
  = EditRecords
  | AdvanceStage
  | MarkGridFinal
  | GivePeerReview
  | ConfirmBound
  | CreateMrc
  | CompleteInvoicingChecklist
  | RaiseEndorsement
  | DecideSanctionsMatch
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name shown on the Admin panel and in refusals.
actionLabel :: Action -> Text
actionLabel action =
  case action of
    EditRecords -> "Edit records"
    AdvanceStage -> "Advance a stage"
    MarkGridFinal -> "Mark a grid Final"
    GivePeerReview -> "Give peer review"
    ConfirmBound -> "Confirm bound"
    CreateMrc -> "Create an MRC"
    CompleteInvoicingChecklist -> "Complete the invoicing preparation checklist"
    RaiseEndorsement -> "Raise an endorsement"
    DecideSanctionsMatch -> "Decide a sanctions match"

-- | Every action, in the order of the Admin panel.
allActions :: [Action]
allActions = [minBound .. maxBound]

-- | A user's identity. Two users may share a name, so the workbench tells
-- them apart by this number and never by name.
newtype UserId = UserId {userIdNumber :: Int}
  deriving (Eq, Ord, Show)

-- | One person who can act in the workbench.
data User = User
  { userId :: UserId
  , userName :: Text
  , userEmail :: Text
  , userRole :: Role
  , userIsAdmin :: Bool
  -- ^ Admin is a mark on top of the role. It opens the Admin panel and
  -- gives no placement action and no task.
  , userIsActive :: Bool
  }
  deriving (Eq, Show)

-- | Why a permission, user or task change was refused.
data PermissionError
  = OnlyAnAdminMayChange
  | CellIsLocked Role Action
  | UserNotFound UserId
  | CannotDeactivateYourself
  | LastActiveAdmin
  | UnknownTaskType Text
  | CannotHoldTask TaskKind Role
  deriving (Eq, Show)

-- | Which roles hold which actions. The constructor is hidden on purpose.
newtype PermissionGrid = PermissionGrid (Map.Map Action (Set.Set Role))
  deriving (Eq, Show)

-- | The grid as shipped. An Admin can change every cell except the locked one.
--
-- Insurance view: Broker, Account Executive and Account Manager place
-- business; Account Executive and Account Manager also create MRCs and
-- complete the invoicing checklist; only Compliance decides a sanctions
-- match; Read only holds nothing.
defaultPermissions :: PermissionGrid
defaultPermissions = PermissionGrid (Map.fromList (map entry allActions))
  where
    entry :: Action -> (Action, Set.Set Role)
    entry action = (action, Set.fromList (defaultHolders action))

    defaultHolders :: Action -> [Role]
    defaultHolders action =
      case action of
        CreateMrc -> [AccountExecutive, AccountManager]
        CompleteInvoicingChecklist -> [AccountExecutive, AccountManager]
        DecideSanctionsMatch -> [Compliance]
        _ -> [Broker, AccountExecutive, AccountManager]

-- | The reason a cell cannot be changed, if it is the locked one.
lockedCellReason :: Role -> Action -> Maybe Text
lockedCellReason role action =
  if role == Broker && action == CreateMrc
    then Just "A Broker cannot create an MRC, by whatever method. This cell is fixed and an Admin cannot change it."
    else Nothing

-- | Does this role hold this action? The locked cell is always "no", even
-- if the table somehow said otherwise.
roleMay :: PermissionGrid -> Role -> Action -> Bool
roleMay (PermissionGrid table) role action =
  case lockedCellReason role action of
    Just _ -> False
    Nothing ->
      case Map.lookup action table of
        Just holders -> Set.member role holders
        Nothing -> False

-- | May this user do this action? An inactive user may do nothing. The
-- Admin mark does not help: it gives no placement action.
userMay :: PermissionGrid -> User -> Action -> Bool
userMay grid user action = userIsActive user && roleMay grid (userRole user) action

-- | An Admin ticks or unticks one cell. Only an active Admin may; the
-- locked cell is refused.
setPermission :: User -> Role -> Action -> Bool -> PermissionGrid -> Either PermissionError PermissionGrid
setPermission actor role action allowed (PermissionGrid table) = do
  checkAdmin actor
  case lockedCellReason role action of
    Just _ -> Left (CellIsLocked role action)
    Nothing -> do
      let holders = Map.findWithDefault Set.empty action table
          updated =
            if allowed
              then Set.insert role holders
              else Set.delete role holders
      Right (PermissionGrid (Map.insert action updated table))

-- | Only an active user with the Admin mark may change settings.
checkAdmin :: User -> Either PermissionError ()
checkAdmin actor =
  if userIsActive actor && userIsAdmin actor
    then Right ()
    else Left OnlyAnAdminMayChange

-- | An Admin switches a user off. Three refusals: the actor is not an
-- Admin, the target is the last active Admin (the Admin panel would become
-- unreachable), or the actor is switching themselves off.
deactivateUser :: UserId -> UserId -> [User] -> Either PermissionError [User]
deactivateUser actorId targetId users = do
  actor <- findUser actorId users
  target <- findUser targetId users
  checkAdmin actor
  let activeAdmins = [u | u <- users, userIsActive u, userIsAdmin u]
  if userIsActive target && userIsAdmin target && length activeAdmins <= 1
    then Left LastActiveAdmin
    else
      if actorId == targetId
        then Left CannotDeactivateYourself
        else Right (map (switchOff targetId) users)
  where
    switchOff :: UserId -> User -> User
    switchOff wanted user =
      if userId user == wanted
        then user {userIsActive = False}
        else user

findUser :: UserId -> [User] -> Either PermissionError User
findUser wanted users =
  case find (\user -> userId user == wanted) users of
    Just user -> Right user
    Nothing -> Left (UserNotFound wanted)

-- | The kinds of task. Peer review and sanctions review belong to an
-- action: only roles holding that action may hold the task. Every other
-- task type is controlled by the Task scope grid.
data TaskKind
  = PeerReviewTask
  | SanctionsReviewTask
  | OrdinaryTask Text
  deriving (Eq, Ord, Show)

-- | The name shown on the task list.
taskKindLabel :: TaskKind -> Text
taskKindLabel kind =
  case kind of
    PeerReviewTask -> "Peer review"
    SanctionsReviewTask -> "Sanctions review"
    OrdinaryTask name -> name

-- | The Task scope grid: for each ordinary task type, which roles may be
-- assigned it and complete it.
newtype TaskScope = TaskScope (Map.Map Text (Set.Set Role))
  deriving (Eq, Show)

-- | A new scope for the given task types: each is ticked for Broker,
-- Account Executive and Account Manager.
defaultTaskScope :: [Text] -> TaskScope
defaultTaskScope taskTypes =
  TaskScope (Map.fromList [(name, defaultTicks) | name <- taskTypes])
  where
    defaultTicks :: Set.Set Role
    defaultTicks = Set.fromList [Broker, AccountExecutive, AccountManager]

-- | An Admin ticks or unticks one task type for one role.
setTaskTick :: User -> Text -> Role -> Bool -> TaskScope -> Either PermissionError TaskScope
setTaskTick actor taskType role ticked (TaskScope table) = do
  checkAdmin actor
  case Map.lookup taskType table of
    Nothing -> Left (UnknownTaskType taskType)
    Just roles ->
      Right
        ( TaskScope
            ( Map.insert
                taskType
                (if ticked then Set.insert role roles else Set.delete role roles)
                table
            )
        )

-- | May a role hold (be assigned, and complete) this kind of task?
roleMayHoldTask :: PermissionGrid -> TaskScope -> Role -> TaskKind -> Bool
roleMayHoldTask grid (TaskScope table) role kind =
  case kind of
    PeerReviewTask -> roleMay grid role GivePeerReview
    SanctionsReviewTask -> roleMay grid role DecideSanctionsMatch
    OrdinaryTask name ->
      case Map.lookup name table of
        Just roles -> Set.member role roles
        Nothing -> False

-- | May this user hold this task? Active users only, and the Admin mark
-- gives nothing here.
userMayHoldTask :: PermissionGrid -> TaskScope -> User -> TaskKind -> Bool
userMayHoldTask grid scope user kind =
  userIsActive user && roleMayHoldTask grid scope (userRole user) kind

-- | The people who appear in the assignee list of a task.
assignableUsers :: PermissionGrid -> TaskScope -> [User] -> TaskKind -> [User]
assignableUsers grid scope users kind =
  [user | user <- users, userMayHoldTask grid scope user kind]

-- | Refuse an assignment to someone who may not hold the task.
checkAssignment :: PermissionGrid -> TaskScope -> User -> TaskKind -> Either PermissionError ()
checkAssignment grid scope user kind =
  if userMayHoldTask grid scope user kind
    then Right ()
    else Left (CannotHoldTask kind (userRole user))

-- | An open task whose holder can no longer hold it is flagged "needs
-- reassigning". The workbench never moves it by itself; a person does.
needsReassigning :: PermissionGrid -> TaskScope -> User -> TaskKind -> Bool
needsReassigning grid scope user kind = not (userMayHoldTask grid scope user kind)
