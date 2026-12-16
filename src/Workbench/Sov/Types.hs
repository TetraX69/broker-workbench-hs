-- | The building blocks of an imported Statement of Values (SOV).
--
-- Insurance view: an SOV is a list of locations. Each location is one row of
-- the client's spreadsheet. We keep the row number from the client's file so
-- that every warning can point back to "row 14 of your file".
module Workbench.Sov.Types
  ( SovValue (..)
  , Severity (..)
  , SovWarning (..)
  , SovRow (..)
  , rowValue
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import Workbench.Sov.Fields (SovField)

-- | What one cell of the schedule holds once it has been cleaned.
--
-- * 'SovMissing': the cell was empty, or said something like "n/a" or "unknown".
-- * 'SovNumber': an exact number (never floating point).
-- * 'SovText': anything else. A money column that holds text such as "TBC"
--   stays as text, so it can be flagged rather than silently read as zero.
data SovValue
  = SovMissing
  | SovText Text
  | SovNumber Scientific
  deriving (Eq, Show)

-- | How serious a warning is, from least to most serious.
data Severity
  = SeverityInfo
  | SeverityReview
  | SeverityWarning
  | SeverityError
  deriving (Eq, Ord, Show)

-- | A note about one location, for the broker to read before relying on it.
data SovWarning = SovWarning
  { sovWarningField :: Maybe SovField
  , sovWarningSeverity :: Severity
  , sovWarningMessage :: Text
  }
  deriving (Eq, Show)

-- | One location (one row of the client's schedule).
data SovRow = SovRow
  { sovRowSourceNumber :: Int
  -- ^ The row number in the client's file, counting from 1.
  , sovRowValues :: Map SovField SovValue
  , sovRowWarnings :: [SovWarning]
  }
  deriving (Eq, Show)

-- | The cleaned value of a field on a row. A field the row has no value for
-- reads as 'SovMissing'.
rowValue :: SovRow -> SovField -> SovValue
rowValue row field = Map.findWithDefault SovMissing field (sovRowValues row)
