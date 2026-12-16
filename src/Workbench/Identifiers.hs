{-# LANGUAGE OverloadedStrings #-}

-- | Identifiers for the Broker Workbench.
--
-- Insurance view: every client, policy period, MRC, line and document carries
-- a reference that never changes and is never reused, even if the item is
-- later withdrawn. The references nest, so the one on a line tells you its
-- client and policy period at a glance:
--
-- > Client       SC-000031
-- > Placement    SC-000031-P02
-- > MRC          SC-000031-P02-M01
-- > Line         SC-000031-P02-M01-L03
-- > Document     SC-000031-P02-D01
-- > Change       SC-000031-P02-C01
-- > Endorsement  SC-000031-P02-M01-E01
-- > Quote req.   SC-000031-P02-Q001
--
-- The numbers come from a 'Sequence', which hands out each number once. The
-- workbench never works an identifier out again when it is shown: it is
-- allocated once and stored.
module Workbench.Identifiers
  ( -- * Identifier scheme
    IdScheme (..)
  , IdentifierError (..)
  , defaultIdScheme
  , mkIdScheme
    -- * Handing out numbers
  , Sequence
  , SequenceNumber
  , newSequence
  , allocateNumber
  , sequenceNumberFromInt
  , sequenceNumberValue
    -- * Identifiers
  , ClientId (..)
  , PlacementId (..)
  , MrcId (..)
  , LineId (..)
  , DocumentId (..)
  , ChangeId (..)
  , EndorsementId (..)
  , QuoteRequestId (..)
  , formatClientId
  , formatPlacementId
  , formatMrcId
  , formatLineId
  , formatDocumentId
  , formatChangeId
  , formatEndorsementId
  , formatQuoteRequestId
  , formatRecordNumber
  ) where

import Data.Char (isAsciiUpper, isDigit, toUpper)
import Data.Text (Text)
import qualified Data.Text as T

-- | How client identifiers look: a short prefix and a fixed number of digits,
-- for example prefix @SC-@ and width 6 gives @SC-000123@.
data IdScheme = IdScheme
  { idSchemePrefix :: Text
  , idSchemeWidth :: Int
  }
  deriving (Eq, Show)

-- | Why an identifier scheme was refused.
data IdentifierError
  = PrefixHasBadCharacters Text
  | PrefixWrongLength Text
  | WidthOutOfRange Int
  deriving (Eq, Show)

-- | The standard scheme: @SC-@ followed by six digits.
defaultIdScheme :: IdScheme
defaultIdScheme = IdScheme {idSchemePrefix = "SC-", idSchemeWidth = 6}

-- | Build a scheme for a firm. The prefix is upper-cased, may contain only
-- the letters A to Z, digits and hyphens, and is 1 to 6 characters long.
-- The number of digits must be between 1 and 12.
mkIdScheme :: Text -> Int -> Either IdentifierError IdScheme
mkIdScheme rawPrefix width = do
  let prefix = T.map toUpper (T.strip rawPrefix)
  if T.null prefix || T.length prefix > 6
    then Left (PrefixWrongLength prefix)
    else
      if not (T.all isAllowedPrefixCharacter prefix)
        then Left (PrefixHasBadCharacters prefix)
        else
          if width < 1 || width > 12
            then Left (WidthOutOfRange width)
            else Right (IdScheme {idSchemePrefix = prefix, idSchemeWidth = width})

-- | Letters A to Z, digits and the hyphen.
isAllowedPrefixCharacter :: Char -> Bool
isAllowedPrefixCharacter character =
  isAsciiUpper character || isDigit character || character == '-'

-- | A counter that hands out 1, 2, 3 and so on, each number only once.
newtype Sequence = Sequence {sequenceNext :: Int}
  deriving (Eq, Show)

-- | A number that has been handed out by a 'Sequence'. It is always 1 or more.
newtype SequenceNumber = SequenceNumber Int
  deriving (Eq, Ord, Show)

-- | A counter that has handed out nothing yet.
newSequence :: Sequence
newSequence = Sequence 1

-- | Take the next number. You get the number and the counter to use next time.
-- Keep the new counter: that is what makes a number impossible to reuse.
allocateNumber :: Sequence -> (SequenceNumber, Sequence)
allocateNumber (Sequence next) = (SequenceNumber next, Sequence (next + 1))

-- | Turn a stored number (for example one read back from the database) into a
-- 'SequenceNumber'. Zero and negative numbers are refused.
sequenceNumberFromInt :: Int -> Maybe SequenceNumber
sequenceNumberFromInt number
  | number >= 1 = Just (SequenceNumber number)
  | otherwise = Nothing

-- | The plain number inside a 'SequenceNumber'.
sequenceNumberValue :: SequenceNumber -> Int
sequenceNumberValue (SequenceNumber number) = number

-- | A client reference such as @SC-000031@.
newtype ClientId = ClientId {clientIdText :: Text}
  deriving (Eq, Ord, Show)

-- | A policy-period reference such as @SC-000031-P02@.
newtype PlacementId = PlacementId {placementIdText :: Text}
  deriving (Eq, Ord, Show)

-- | An MRC reference such as @SC-000031-P02-M01@.
newtype MrcId = MrcId {mrcIdText :: Text}
  deriving (Eq, Ord, Show)

-- | A line reference such as @SC-000031-P02-M01-L03@.
newtype LineId = LineId {lineIdText :: Text}
  deriving (Eq, Ord, Show)

-- | A document reference such as @SC-000031-P02-D01@.
newtype DocumentId = DocumentId {documentIdText :: Text}
  deriving (Eq, Ord, Show)

-- | A post-bind change reference such as @SC-000031-P02-C01@.
newtype ChangeId = ChangeId {changeIdText :: Text}
  deriving (Eq, Ord, Show)

-- | An endorsement reference such as @SC-000031-P02-M01-E01@.
newtype EndorsementId = EndorsementId {endorsementIdText :: Text}
  deriving (Eq, Ord, Show)

-- | An insurer quote-request reference such as @SC-000031-P02-Q001@.
newtype QuoteRequestId = QuoteRequestId {quoteRequestIdText :: Text}
  deriving (Eq, Ord, Show)

-- | Write a number with leading zeros up to the given width. A number that is
-- longer than the width is never cut short: 123 stays 123.
padNumber :: Int -> SequenceNumber -> Text
padNumber width (SequenceNumber number) =
  let digits = T.pack (show number)
      missingZeros = max 0 (width - T.length digits)
   in T.append (T.replicate missingZeros "0") digits

-- | Make a client reference from the scheme and the client's number.
formatClientId :: IdScheme -> SequenceNumber -> ClientId
formatClientId scheme number =
  ClientId (T.append (idSchemePrefix scheme) (padNumber (idSchemeWidth scheme) number))

-- | Make a policy-period reference: the client reference, then @-P@ and two digits.
formatPlacementId :: ClientId -> SequenceNumber -> PlacementId
formatPlacementId client number =
  PlacementId (T.concat [clientIdText client, "-P", padNumber 2 number])

-- | Make an MRC reference: the policy-period reference, then @-M@ and two digits.
formatMrcId :: PlacementId -> SequenceNumber -> MrcId
formatMrcId placement number =
  MrcId (T.concat [placementIdText placement, "-M", padNumber 2 number])

-- | Make a line reference: the MRC reference, then @-L@ and two digits.
formatLineId :: MrcId -> SequenceNumber -> LineId
formatLineId mrc number =
  LineId (T.concat [mrcIdText mrc, "-L", padNumber 2 number])

-- | Make a document reference: the policy-period reference, then @-D@ and two digits.
formatDocumentId :: PlacementId -> SequenceNumber -> DocumentId
formatDocumentId placement number =
  DocumentId (T.concat [placementIdText placement, "-D", padNumber 2 number])

-- | Make a change reference: the policy-period reference, then @-C@ and two digits.
formatChangeId :: PlacementId -> SequenceNumber -> ChangeId
formatChangeId placement number =
  ChangeId (T.concat [placementIdText placement, "-C", padNumber 2 number])

-- | Make an endorsement reference: the MRC reference, then @-E@ and two digits.
formatEndorsementId :: MrcId -> SequenceNumber -> EndorsementId
formatEndorsementId mrc number =
  EndorsementId (T.concat [mrcIdText mrc, "-E", padNumber 2 number])

-- | Make a quote-request reference: the policy-period reference, then @-Q@ and three digits.
formatQuoteRequestId :: PlacementId -> SequenceNumber -> QuoteRequestId
formatQuoteRequestId placement number =
  QuoteRequestId (T.concat [placementIdText placement, "-Q", padNumber 3 number])

-- | The record number shown next to the placement reference, for example @#601@.
formatRecordNumber :: SequenceNumber -> Text
formatRecordNumber number = T.cons '#' (padNumber 1 number)
