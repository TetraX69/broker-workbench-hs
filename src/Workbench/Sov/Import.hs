{-# LANGUAGE OverloadedStrings #-}

-- | Reading a client's Statement of Values (SOV) file.
--
-- Insurance view: clients send schedules as spreadsheets in every shape:
-- title rows above the headings, renamed columns, a TOTAL row at the bottom.
-- This module turns such a file into a clean list of locations and tells the
-- broker what it did:
--
-- 1. read the file (CSV only for now; see 'ImportError' for what is refused);
-- 2. find the real heading row, even below title rows;
-- 3. match the client's headings to the workbench's fields;
-- 4. clean each cell (blank markers such as "n/a", "$1,000", postal codes
--    that lost their leading zero);
-- 5. drop total and subtotal rows, so values are never counted twice;
-- 6. warn about anything a broker should check before relying on the row.
module Workbench.Sov.Import
  ( -- * Errors
    ImportError (..)
  , describeImportError
    -- * Result
  , SovImport (..)
  , RawTable (..)
    -- * Reading
  , importSovFile
  , importSovBytes
  , importSovText
  , importWithMapping
  , buildRawTable
    -- * Pieces (exported so they can be tested one by one)
  , parseCsv
  , sniffDelimiter
  , cleanCell
  , tidyPostalCode
  , isTotalLabel
  ) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (chr, isAlphaNum, isAscii, isDigit, toLower)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath (takeExtension)
import Workbench.Money
import Workbench.Sov.Fields
import Workbench.Sov.Tiv
import Workbench.Sov.Types

-- | Why a file could not be read.
data ImportError
  = FileTooLarge
  | UnsupportedFileType
  | ExcelNotYetSupported
  | FileUnreadable Text
  | EmptyFile
  | TooManyRows
  | TooManyColumns
  | NoHeaderRow
  | NoDataRows
  deriving (Eq, Show)

-- | A plain-English explanation to show the broker.
describeImportError :: ImportError -> Text
describeImportError importError =
  case importError of
    FileTooLarge -> "The file is larger than 12 MB."
    UnsupportedFileType -> "Upload an .xls, .xlsx, or .csv spreadsheet."
    ExcelNotYetSupported ->
      "Excel files (.xls, .xlsx) are not read yet. Save the schedule as CSV and upload that."
    FileUnreadable reason -> T.append "The file could not be read: " reason
    EmptyFile -> "The workbook has no non-empty rows."
    TooManyRows -> "The schedule has more than 10,000 rows."
    TooManyColumns -> "The schedule has more than 150 columns."
    NoHeaderRow -> "Could not find a header row with at least two named columns."
    NoDataRows -> "No data rows were found below the header."

-- | The file once the heading row is found, before any cleaning.
data RawTable = RawTable
  { rawTableHeaderRow :: Int
  -- ^ Which row of the file holds the headings (counting from 1).
  , rawTableColumns :: [Text]
  -- ^ The usable column names. Unnamed columns are dropped; repeated names
  -- become "name (2)", "name (3)".
  , rawTableRows :: [(Int, [(Text, Text)])]
  -- ^ Each data row: its row number in the file, then (column, cell) pairs.
  }
  deriving (Eq, Show)

-- | A schedule that has been read, with everything we did to it.
data SovImport = SovImport
  { sovImportHeaderRow :: Int
  , sovImportColumns :: [Text]
  , sovImportMapping :: ColumnMapping
  , sovImportIgnoredColumns :: [Text]
  -- ^ Columns in the file that matched no field.
  , sovImportRows :: [SovRow]
  , sovImportExcludedRows :: [Int]
  -- ^ Row numbers recognised as totals or subtotals and left out.
  , sovImportSummary :: ValueSummary
  }
  deriving (Eq, Show)

maximumFileBytes :: Int
maximumFileBytes = 12 * 1024 * 1024

maximumRows :: Int
maximumRows = 10000

maximumColumns :: Int
maximumColumns = 150

-- | How many rows from the top we look through to find the headings.
headerSearchRows :: Int
headerSearchRows = 30

-- ---------------------------------------------------------------------------
-- Reading the file

-- | Read a schedule from disk. Only CSV is supported at present.
importSovFile :: FilePath -> IO (Either ImportError SovImport)
importSovFile path = do
  let extension = map toLower (takeExtension path)
  if extension == ".csv"
    then do
      attempt <- try (BS.readFile path) :: IO (Either IOException ByteString)
      case attempt of
        Left problem -> return (Left (FileUnreadable (T.pack (show problem))))
        Right bytes -> return (importSovBytes bytes)
    else
      if extension == ".xls" || extension == ".xlsx"
        then return (Left ExcelNotYetSupported)
        else return (Left UnsupportedFileType)

-- | Read a schedule from the raw bytes of a CSV file. UTF-8 is expected;
-- a file that is not valid UTF-8 is read as Latin-1 instead.
importSovBytes :: ByteString -> Either ImportError SovImport
importSovBytes bytes =
  if BS.length bytes > maximumFileBytes
    then Left FileTooLarge
    else importSovText (decodeBytes bytes)

-- | Decode UTF-8, falling back to Latin-1, and drop a leading byte-order mark.
decodeBytes :: ByteString -> Text
decodeBytes bytes =
  case TE.decodeUtf8' bytes of
    Right text -> dropByteOrderMark text
    Left _ -> dropByteOrderMark (T.pack (map (chr . fromIntegral) (BS.unpack bytes)))

dropByteOrderMark :: Text -> Text
dropByteOrderMark text = maybe text id (T.stripPrefix "\65279" text)

-- | Read a schedule from CSV text, guessing the delimiter and the mapping.
importSovText :: Text -> Either ImportError SovImport
importSovText text = do
  table <- buildRawTable (parseCsv (sniffDelimiter text) text)
  let mapping = suggestMapping (rawTableColumns table)
  return (importWithMapping mapping table)

-- ---------------------------------------------------------------------------
-- CSV text

-- | Pick the column separator: comma, tab, semicolon or pipe. We count
-- separators on the first lines and prefer the one that appears the same
-- number of times on the most lines.
sniffDelimiter :: Text -> Char
sniffDelimiter text =
  case sortOn (negate . snd) scored of
    ((best, score) : _) | score > 0 -> best
    _ -> ','
  where
    sampleLines :: [Text]
    sampleLines = take 12 (filter (not . T.null . T.strip) (T.splitOn "\n" text))

    candidates :: [Char]
    candidates = [',', '\t', ';', '|']

    scored :: [(Char, Int)]
    scored = [(candidate, scoreFor candidate) | candidate <- candidates]

    scoreFor :: Char -> Int
    scoreFor candidate =
      let counts = filter (> 0) (map (countOutsideQuotes candidate) sampleLines)
          frequencies = Map.toList (Map.fromListWith (+) [(count, 1 :: Int) | count <- counts])
          bestFrequency = foldl' (\best entry -> if rank entry > rank best then entry else best) (0, 0) frequencies
       in if null counts then 0 else snd bestFrequency * 100 + fst bestFrequency

    rank :: (Int, Int) -> (Int, Int)
    rank (count, frequency) = (frequency, count)

-- | How many times a separator appears in a line, ignoring quoted text.
countOutsideQuotes :: Char -> Text -> Int
countOutsideQuotes separator line = snd (T.foldl' step (False, 0) line)
  where
    step :: (Bool, Int) -> Char -> (Bool, Int)
    step (insideQuotes, count) character
      | character == '"' = (not insideQuotes, count)
      | character == separator && not insideQuotes = (insideQuotes, count + 1)
      | otherwise = (insideQuotes, count)

-- | Split CSV text into records of cells. Handles quoted cells, doubled
-- quotes inside them, and line breaks inside quotes. A carriage return is
-- ignored.
parseCsv :: Char -> Text -> [[Text]]
parseCsv separator input = go (T.unpack input) False [] [] []
  where
    go :: String -> Bool -> String -> [Text] -> [[Text]] -> [[Text]]
    go [] _ cell row rows = finish cell row rows
    go ('"' : '"' : rest) True cell row rows = go rest True ('"' : cell) row rows
    go ('"' : rest) insideQuotes cell row rows = go rest (not insideQuotes) cell row rows
    go (character : rest) True cell row rows = go rest True (character : cell) row rows
    go ('\r' : rest) False cell row rows = go rest False cell row rows
    go ('\n' : rest) False cell row rows = go rest False [] [] (reverse (endCell cell : row) : rows)
    go (character : rest) False cell row rows
      | character == separator = go rest False [] (endCell cell : row) rows
      | otherwise = go rest False (character : cell) row rows

    endCell :: String -> Text
    endCell cell = T.pack (reverse cell)

    finish :: String -> [Text] -> [[Text]] -> [[Text]]
    finish cell row rows
      | null cell && null row = reverse rows
      | otherwise = reverse (reverse (endCell cell : row) : rows)

-- ---------------------------------------------------------------------------
-- Finding the heading row

-- | Find the heading row and arrange the rows beneath it.
buildRawTable :: [[Text]] -> Either ImportError RawTable
buildRawTable records
  | length records > maximumRows + headerSearchRows = Left TooManyRows
  | null filledRecords = Left EmptyFile
  | null candidates = Left NoHeaderRow
  | length headerCells > maximumColumns = Left TooManyColumns
  | null dataRecords = Left NoDataRows
  | length dataRecords > maximumRows = Left TooManyRows
  | otherwise =
      Right
        RawTable
          { rawTableHeaderRow = headerNumber
          , rawTableColumns = map snd columns
          , rawTableRows = map alignRow dataRecords
          }
  where
    numbered :: [(Int, [Text])]
    numbered = zip [1 ..] records

    filledRecords :: [(Int, [Text])]
    filledRecords = filter (not . isBlankRecord . snd) numbered

    candidates :: [(Int, [Text])]
    candidates = filter ((>= 2) . filledCount . snd) (take headerSearchRows filledRecords)

    (headerNumber, headerCells) = bestHeader candidates

    dataRecords :: [(Int, [Text])]
    dataRecords = filter ((> headerNumber) . fst) filledRecords

    columns :: [(Int, Text)]
    columns = uniqueColumns headerCells

    alignRow :: (Int, [Text]) -> (Int, [(Text, Text)])
    alignRow (number, cells) =
      (number, [(name, cellAt position cells) | (position, name) <- columns])

-- | The candidate row that matches the most known fields; on a tie, the
-- earliest one. Only called with at least one candidate.
bestHeader :: [(Int, [Text])] -> (Int, [Text])
bestHeader candidates =
  case candidates of
    [] -> (0, [])
    (first : rest) -> foldl' pickBetter first rest
  where
    pickBetter :: (Int, [Text]) -> (Int, [Text]) -> (Int, [Text])
    pickBetter best challenger =
      if headerScore (snd challenger) > headerScore (snd best) then challenger else best

isBlankRecord :: [Text] -> Bool
isBlankRecord cells = all (T.null . T.strip) cells

filledCount :: [Text] -> Int
filledCount cells = length (filter (not . T.null . T.strip) cells)

cellAt :: Int -> [Text] -> Text
cellAt position cells =
  case drop position cells of
    (cell : _) -> cell
    [] -> ""

-- | Give each heading a unique name and drop blank or "Unnamed" headings.
-- Each result keeps the position of its column in the file.
uniqueColumns :: [Text] -> [(Int, Text)]
uniqueColumns headings = reverse (snd (foldl' step (Map.empty, []) (zip [0 ..] headings)))
  where
    step :: (Map.Map Text Int, [(Int, Text)]) -> (Int, Text) -> (Map.Map Text Int, [(Int, Text)])
    step (seen, kept) (position, heading) =
      let name = T.strip heading
          key = T.toLower name
       in if T.null name || T.isPrefixOf "unnamed" key
            then (seen, kept)
            else
              let timesSeen = Map.findWithDefault 0 key seen + 1
                  finalName =
                    if timesSeen == 1
                      then name
                      else T.concat [name, " (", T.pack (show timesSeen), ")"]
               in (Map.insert key timesSeen seen, (position, finalName) : kept)

-- ---------------------------------------------------------------------------
-- Cleaning cells

-- | Words that mean "no value here".
missingMarkers :: [Text]
missingMarkers = ["", "n/a", "na", "n.a.", "not available", "not provided", "unknown", "-", "--"]

-- | Clean one cell according to the kind of field it feeds.
cleanCell :: SovField -> Text -> SovValue
cleanCell field raw
  | T.toLower stripped `elem` missingMarkers = SovMissing
  | otherwise =
      case fieldKind field of
        TextKind -> SovText (tidyText field stripped)
        _ ->
          case parseLooseDecimal stripped of
            Just amount -> SovNumber amount
            Nothing -> SovText stripped
  where
    stripped :: Text
    stripped = T.strip raw

tidyText :: SovField -> Text -> Text
tidyText field text =
  if field == FieldPostalCode then tidyPostalCode text else text

-- | Repair postal codes that a spreadsheet has damaged: "2101.0" becomes
-- "2101", and a US ZIP of one to four digits gets its leading zeros back
-- ("2101" becomes "02101"). Codes with letters (Canada, UK) are left alone.
tidyPostalCode :: Text -> Text
tidyPostalCode code =
  let withoutDecimal = dropTrailingPointZero code
   in if T.all isDigit withoutDecimal && not (T.null withoutDecimal) && T.length withoutDecimal < 5
        then T.append (T.replicate (5 - T.length withoutDecimal) "0") withoutDecimal
        else withoutDecimal
  where
    dropTrailingPointZero :: Text -> Text
    dropTrailingPointZero text =
      case T.stripSuffix ".0" text of
        Just whole | not (T.null whole) && T.all isDigit whole -> whole
        _ -> text

-- ---------------------------------------------------------------------------
-- From raw rows to locations

-- | A row after cleaning but before warnings are attached.
data CleanedRow = CleanedRow
  { cleanedRowNumber :: Int
  , cleanedRowCells :: [Text]
  , cleanedRowValues :: Map.Map SovField SovValue
  }

-- | Turn a raw table into locations using the given column mapping.
-- Use this directly when the broker has corrected the suggested mapping.
importWithMapping :: ColumnMapping -> RawTable -> SovImport
importWithMapping mapping table =
  SovImport
    { sovImportHeaderRow = rawTableHeaderRow table
    , sovImportColumns = rawTableColumns table
    , sovImportMapping = mapping
    , sovImportIgnoredColumns = [column | column <- rawTableColumns table, column `notElem` Map.elems mapping]
    , sovImportRows = finalRows
    , sovImportExcludedRows = excludedNumbers
    , sovImportSummary = summariseValues mapping finalRows
    }
  where
    cleaned :: [CleanedRow]
    cleaned = map (cleanRow mapping) (rawTableRows table)

    (retained, excludedNumbers) = dropTotalRows mapping cleaned

    finalRows :: [SovRow]
    finalRows = map (finishRow mapping) retained

-- | Clean every mapped cell of one row.
cleanRow :: ColumnMapping -> (Int, [(Text, Text)]) -> CleanedRow
cleanRow mapping (number, cells) =
  CleanedRow
    { cleanedRowNumber = number
    , cleanedRowCells = map snd cells
    , cleanedRowValues = Map.mapWithKey cleanFor mapping
    }
  where
    cleanFor :: SovField -> Text -> SovValue
    cleanFor field column = cleanCell field (Map.findWithDefault "" column (Map.fromList cells))

-- | Attach the broker-facing warnings to a retained row.
finishRow :: ColumnMapping -> CleanedRow -> SovRow
finishRow mapping cleanedRow =
  SovRow
    { sovRowSourceNumber = cleanedRowNumber cleanedRow
    , sovRowValues = cleanedRowValues cleanedRow
    , sovRowWarnings = identityWarnings ++ locationValueWarnings mapping bare
    }
  where
    bare :: SovRow
    bare =
      SovRow
        { sovRowSourceNumber = cleanedRowNumber cleanedRow
        , sovRowValues = cleanedRowValues cleanedRow
        , sovRowWarnings = []
        }

    isBlankField :: SovField -> Bool
    isBlankField field = rowValue bare field == SovMissing

    identityWarnings :: [SovWarning]
    identityWarnings = nameWarnings ++ addressWarnings

    nameWarnings :: [SovWarning]
    nameWarnings
      | not (Map.member FieldPropertyName mapping) =
          [SovWarning (Just FieldPropertyName) SeverityError "No property name was mapped for this row."]
      | isBlankField FieldPropertyName =
          [SovWarning (Just FieldPropertyName) SeverityError "Property name is missing for this row."]
      | otherwise = []

    addressWarnings :: [SovWarning]
    addressWarnings
      | isBlankField FieldAddress =
          [ SovWarning
              (Just FieldAddress)
              SeverityWarning
              "Address is missing; geocoding and location checks may not work."
          ]
      | otherwise = []

-- ---------------------------------------------------------------------------
-- Total and subtotal rows

-- | The fields that identify where a location is.
locationFields :: [SovField]
locationFields = [FieldAddress, FieldCity, FieldPostalCode]

-- | What we know about the rows kept so far, used to spot a total row.
data TotalsState = TotalsState
  { totalsKept :: [CleanedRow]
  -- ^ Rows kept, most recent first.
  , totalsKeptCount :: Int
  , totalsRunningSums :: Map.Map SovField Scientific
  , totalsExcluded :: [Int]
  -- ^ Excluded row numbers, most recent first.
  }

-- | Remove total and subtotal rows. A row is a total when it has no location
-- details and either says "Total" (or similar) in some cell, or its numbers
-- all equal the running column sums of the rows above it.
-- If the schedule has no address, city or postal code column at all, nothing
-- is removed, because we could not tell a total from a location.
dropTotalRows :: ColumnMapping -> [CleanedRow] -> ([CleanedRow], [Int])
dropTotalRows mapping rows
  | not (any (`Map.member` mapping) locationFields) = (rows, [])
  | otherwise =
      let final = foldl' step (TotalsState [] 0 Map.empty []) rows
       in (reverse (totalsKept final), reverse (totalsExcluded final))
  where
    step :: TotalsState -> CleanedRow -> TotalsState
    step state row =
      if isTotalRow mapping state row
        then state {totalsExcluded = cleanedRowNumber row : totalsExcluded state}
        else
          TotalsState
            { totalsKept = row : totalsKept state
            , totalsKeptCount = totalsKeptCount state + 1
            , totalsRunningSums = addToSums (totalsRunningSums state) row
            , totalsExcluded = totalsExcluded state
            }

-- | Add a kept row's numbers to the running column sums.
addToSums :: Map.Map SovField Scientific -> CleanedRow -> Map.Map SovField Scientific
addToSums sums row = foldl' add sums (numericCells row)
  where
    add :: Map.Map SovField Scientific -> (SovField, Scientific) -> Map.Map SovField Scientific
    add current (field, amount) = Map.insertWith (+) field amount current

-- | The numeric cells of a row, for money and number fields.
numericCells :: CleanedRow -> [(SovField, Scientific)]
numericCells row =
  [ (field, amount)
  | (field, SovNumber amount) <- Map.toList (cleanedRowValues row)
  , fieldKind field /= TextKind
  ]

isTotalRow :: ColumnMapping -> TotalsState -> CleanedRow -> Bool
isTotalRow mapping state row =
  hasNoLocationDetails && (sayTotal || matchesRunningSums)
  where
    hasNoLocationDetails :: Bool
    hasNoLocationDetails =
      all
        (\field -> not (Map.member field mapping) || fieldIsBlank field)
        locationFields

    fieldIsBlank :: SovField -> Bool
    fieldIsBlank field = Map.findWithDefault SovMissing field (cleanedRowValues row) == SovMissing

    sayTotal :: Bool
    sayTotal = any isTotalLabel (cleanedRowCells row)

    matchesRunningSums :: Bool
    matchesRunningSums =
      totalsKeptCount state >= 2
        && not (null cells)
        && any (\(_, amount) -> amount /= 0) cells
        && all agrees cells
      where
        cells :: [(SovField, Scientific)]
        cells = numericCells row

        agrees :: (SovField, Scientific) -> Bool
        agrees (field, amount) =
          let columnSum = Map.findWithDefault 0 field (totalsRunningSums state)
              tolerance = max 0.5 (abs columnSum * 0.000000001)
           in abs (amount - columnSum) <= tolerance

-- | Does a cell start with "Total", "Grand total", "Subtotal" or "Sum" (as a
-- whole word) and run to at most 40 characters?
--
-- This only reads the wording. A location that happens to be called "Total
-- Loss Warehouse" passes this test, but it is still kept as a location,
-- because a total row must also have no address, city or postal code (see
-- 'dropTotalRows').
isTotalLabel :: Text -> Bool
isTotalLabel cell =
  T.length cell <= 40 && any startsWithKeyword keywords
  where
    normalised :: Text
    normalised = T.unwords (T.words (T.toLower cell))

    keywords :: [Text]
    keywords =
      [ "grand total", "grand totals"
      , "sub-total", "sub-totals", "sub total", "sub totals", "sub- total", "sub- totals"
      , "subtotal", "subtotals"
      , "total", "totals"
      , "sum"
      ]

    startsWithKeyword :: Text -> Bool
    startsWithKeyword keyword =
      case T.stripPrefix keyword normalised of
        Nothing -> False
        Just rest ->
          case T.uncons rest of
            Nothing -> True
            Just (next, _) -> not (isAscii next && isAlphaNum next)
