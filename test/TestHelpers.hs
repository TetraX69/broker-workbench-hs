-- | Small helpers shared by the specs.
module TestHelpers
  ( unwrap
  ) where

-- | Take the value out of a 'Right'. If the test set-up itself is wrong
-- (a 'Left'), stop with a message that shows why.
unwrap :: Show problem => Either problem value -> value
unwrap result =
  case result of
    Right value -> value
    Left problem -> error ("test set-up was refused: " ++ show problem)
