{-# LANGUAGE OverloadedStrings #-}

-- | Small helpers shared by the specs.
module TestHelpers
  ( unwrap
  , testUser
  , testAdmin
  ) where

import Data.Text (Text)
import Workbench.Permissions

-- | Take the value out of a 'Right'. If the test set-up itself is wrong
-- (a 'Left'), stop with a message that shows why.
unwrap :: Show problem => Either problem value -> value
unwrap result =
  case result of
    Right value -> value
    Left problem -> error ("test set-up was refused: " ++ show problem)

-- | An active user with the given number, name and role (not an Admin).
testUser :: Int -> Text -> Role -> User
testUser number name role =
  User
    { userId = UserId number
    , userName = name
    , userEmail = name <> "@example.com"
    , userRole = role
    , userIsAdmin = False
    , userIsActive = True
    }

-- | The same, with the Admin mark.
testAdmin :: Int -> Text -> Role -> User
testAdmin number name role = (testUser number name role) {userIsAdmin = True}
