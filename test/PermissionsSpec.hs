{-# LANGUAGE OverloadedStrings #-}

-- | Tests for roles, the permission grid, users and task scope.
module PermissionsSpec (spec) where

import Test.Hspec
import TestHelpers (testAdmin, testUser, unwrap)
import Workbench.Permissions

broker, executive, manager, compliance, readOnly :: User
broker = testUser 1 "Briscoe" Broker
executive = testUser 2 "Palmer" AccountExecutive
manager = testUser 3 "Quinn" AccountManager
compliance = testUser 4 "Whitlock" Compliance
readOnly = testUser 5 "Sanders" ReadOnly

admin :: User
admin = testAdmin 9 "Rowe" AccountExecutive

-- | The default table of the specification, written out in full: for each
-- action, the roles that hold it.
expectedHolders :: Action -> [Role]
expectedHolders action =
  case action of
    CreateMrc -> [AccountExecutive, AccountManager]
    CompleteInvoicingChecklist -> [AccountExecutive, AccountManager]
    DecideSanctionsMatch -> [Compliance]
    _ -> [Broker, AccountExecutive, AccountManager]

spec :: Spec
spec = do
  describe "the default permission grid" $ do
    it "matches the specification for all 5 roles and 9 actions" $ do
      mapM_
        ( \action ->
            mapM_
              ( \role ->
                  (action, role, roleMay defaultPermissions role action)
                    `shouldBe` (action, role, role `elem` expectedHolders action)
              )
              allRoles
        )
        allActions

    it "has 5 roles and 9 actions" $ do
      length allRoles `shouldBe` 5
      length allActions `shouldBe` 9

    it "never lets a Broker create an MRC" $ do
      roleMay defaultPermissions Broker CreateMrc `shouldBe` False
      userMay defaultPermissions broker CreateMrc `shouldBe` False

    it "gives Compliance nothing but the sanctions decision" $ do
      [action | action <- allActions, roleMay defaultPermissions Compliance action]
        `shouldBe` [DecideSanctionsMatch]

    it "gives Read only nothing" $ do
      [action | action <- allActions, roleMay defaultPermissions ReadOnly action] `shouldBe` []

  describe "users" $ do
    it "an inactive user may do nothing" $ do
      userMay defaultPermissions (broker {userIsActive = False}) EditRecords `shouldBe` False

    it "the Admin mark gives no placement action" $ do
      let readOnlyAdmin = testAdmin 10 "Keating" ReadOnly
      userMay defaultPermissions readOnlyAdmin EditRecords `shouldBe` False

  describe "changing the grid" $ do
    it "lets an Admin tick a cell" $ do
      let grid = unwrap (setPermission admin ReadOnly EditRecords True defaultPermissions)
      roleMay grid ReadOnly EditRecords `shouldBe` True
      userMay grid readOnly EditRecords `shouldBe` True

    it "lets an Admin untick a cell" $ do
      let grid = unwrap (setPermission admin Broker MarkGridFinal False defaultPermissions)
      userMay grid broker MarkGridFinal `shouldBe` False
      userMay grid executive MarkGridFinal `shouldBe` True

    it "refuses someone who is not an Admin" $ do
      setPermission broker ReadOnly EditRecords True defaultPermissions
        `shouldBe` Left OnlyAnAdminMayChange

    it "refuses an inactive Admin" $ do
      setPermission (admin {userIsActive = False}) ReadOnly EditRecords True defaultPermissions
        `shouldBe` Left OnlyAnAdminMayChange

    it "refuses the locked cell, even for an Admin" $ do
      setPermission admin Broker CreateMrc True defaultPermissions
        `shouldBe` Left (CellIsLocked Broker CreateMrc)
      lockedCellReason Broker CreateMrc `shouldNotBe` Nothing
      lockedCellReason Broker EditRecords `shouldBe` Nothing

  describe "deactivating a user" $ do
    let users = [admin, testAdmin 11 "Keating" ReadOnly, broker]

    it "switches the target off" $ do
      let remaining = unwrap (deactivateUser (UserId 9) (UserId 1) users)
      map userIsActive remaining `shouldBe` [True, True, False]

    it "refuses an actor who is not an Admin" $ do
      deactivateUser (UserId 1) (UserId 11) users `shouldBe` Left OnlyAnAdminMayChange

    it "refuses switching off yourself" $ do
      deactivateUser (UserId 9) (UserId 9) users `shouldBe` Left CannotDeactivateYourself

    it "refuses switching off the last active Admin" $ do
      let onlyOne = [admin, (testAdmin 11 "Keating" ReadOnly) {userIsActive = False}, broker]
      deactivateUser (UserId 9) (UserId 9) onlyOne `shouldBe` Left LastActiveAdmin

    it "refuses a user who does not exist" $ do
      deactivateUser (UserId 9) (UserId 77) users `shouldBe` Left (UserNotFound (UserId 77))

  describe "task scope" $ do
    let scope = defaultTaskScope ["Prepare slip", "Chase quotes"]
        slip = OrdinaryTask "Prepare slip"

    it "ticks Broker, Account Executive and Account Manager by default" $ do
      map (\user -> userMayHoldTask defaultPermissions scope user slip) [broker, executive, manager]
        `shouldBe` [True, True, True]
      map (\user -> userMayHoldTask defaultPermissions scope user slip) [compliance, readOnly]
        `shouldBe` [False, False]

    it "gives the Admin mark nothing: only the role counts" $ do
      userMayHoldTask defaultPermissions scope (testAdmin 10 "Keating" ReadOnly) slip `shouldBe` False

    it "does not let an inactive user hold a task" $ do
      userMayHoldTask defaultPermissions scope (broker {userIsActive = False}) slip `shouldBe` False

    it "sends a peer review task only to roles that may give peer review" $ do
      userMayHoldTask defaultPermissions scope broker PeerReviewTask `shouldBe` True
      userMayHoldTask defaultPermissions scope compliance PeerReviewTask `shouldBe` False

    it "sends a sanctions review task only to roles that may decide a match" $ do
      userMayHoldTask defaultPermissions scope compliance SanctionsReviewTask `shouldBe` True
      userMayHoldTask defaultPermissions scope broker SanctionsReviewTask `shouldBe` False

    it "follows the permission grid for tasks that belong to an action" $ do
      let grid = unwrap (setPermission admin Broker GivePeerReview False defaultPermissions)
      userMayHoldTask grid scope broker PeerReviewTask `shouldBe` False

    it "lets an Admin tick a task type for another role" $ do
      let widened = unwrap (setTaskTick admin "Prepare slip" Compliance True scope)
      userMayHoldTask defaultPermissions widened compliance slip `shouldBe` True

    it "refuses a tick from a non-Admin, or for an unknown task type" $ do
      setTaskTick broker "Prepare slip" Compliance True scope `shouldBe` Left OnlyAnAdminMayChange
      setTaskTick admin "Nonsense" Compliance True scope `shouldBe` Left (UnknownTaskType "Nonsense")

    it "lists only the people who may be assigned the task" $ do
      let everyone = [broker, executive, compliance, readOnly, executive {userIsActive = False, userId = UserId 20}]
      map userId (assignableUsers defaultPermissions scope everyone slip) `shouldBe` [UserId 1, UserId 2]

    it "refuses an assignment to someone who may not hold the task" $ do
      checkAssignment defaultPermissions scope compliance slip `shouldBe` Left (CannotHoldTask slip Compliance)
      checkAssignment defaultPermissions scope broker slip `shouldBe` Right ()

    it "flags an open task whose holder lost the tick, and moves nothing itself" $ do
      let narrowed = unwrap (setTaskTick admin "Prepare slip" Broker False scope)
      needsReassigning defaultPermissions scope broker slip `shouldBe` False
      needsReassigning defaultPermissions narrowed broker slip `shouldBe` True

  describe "labels" $ do
    it "names every role and action" $ do
      map roleLabel allRoles
        `shouldBe` ["Broker", "Account Executive", "Account Manager", "Compliance", "Read only"]
      actionLabel DecideSanctionsMatch `shouldBe` "Decide a sanctions match"
      taskKindLabel (OrdinaryTask "Prepare slip") `shouldBe` "Prepare slip"
