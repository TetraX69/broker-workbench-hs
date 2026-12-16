{-# LANGUAGE OverloadedStrings #-}

-- | Tests for reading a client's schedule of values: CSV details, finding the
-- heading row, cleaning cells, dropping total rows, and the golden check of
-- every sample schedule against the specification's Appendix B.
module Sov.ImportSpec (spec) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Scientific (scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (getTemporaryDirectory)
import System.FilePath ((</>))
import Test.Hspec
import Workbench.Money
import Workbench.Sov.Fields
import Workbench.Sov.Import
import Workbench.Sov.Tiv
import Workbench.Sov.Types

fixtureFolder :: FilePath
fixtureFolder = "test/fixtures/sov"

-- | Read inline CSV text, failing the test with the broker-facing message
-- if the import is refused.
importOrFail :: Text -> IO SovImport
importOrFail csvText =
  case importSovText csvText of
    Right imported -> return imported
    Left problem -> do
      expectationFailure (T.unpack (describeImportError problem))
      fail "import refused"

rowNumbers :: SovImport -> [Int]
rowNumbers imported = map sovRowSourceNumber (sovImportRows imported)

spec :: Spec
spec = do
  csvSpec
  headerSpec
  cleaningSpec
  totalRowSpec
  warningSpec
  bytesAndFilesSpec
  goldenSpec

-- ---------------------------------------------------------------------------

csvSpec :: Spec
csvSpec = do
  describe "parseCsv" $ do
    it "splits simple rows" $ do
      parseCsv ',' "a,b,c\n1,2,3\n" `shouldBe` [["a", "b", "c"], ["1", "2", "3"]]

    it "keeps a comma inside quotes" $ do
      parseCsv ',' "\"Smith, John\",5\n" `shouldBe` [["Smith, John", "5"]]

    it "reads doubled quotes as one quote" $ do
      parseCsv ',' "\"6\"\" pipe\",1\n" `shouldBe` [["6\" pipe", "1"]]

    it "keeps a line break inside quotes" $ do
      parseCsv ',' "\"line one\nline two\",x\n" `shouldBe` [["line one\nline two", "x"]]

    it "ignores carriage returns (Windows line endings)" $ do
      parseCsv ',' "a,b\r\n1,2\r\n" `shouldBe` [["a", "b"], ["1", "2"]]

    it "keeps the last row when there is no final line break" $ do
      parseCsv ',' "a,b\n1,2" `shouldBe` [["a", "b"], ["1", "2"]]

    it "keeps empty cells and blank rows" $ do
      parseCsv ',' "a,,c\n\nx,y,z\n" `shouldBe` [["a", "", "c"], [""], ["x", "y", "z"]]

    it "returns nothing for empty text" $ do
      parseCsv ',' "" `shouldBe` []

  describe "sniffDelimiter" $ do
    it "picks the comma by default" $ do
      sniffDelimiter "a,b,c\n1,2,3\n" `shouldBe` ','

    it "picks the semicolon" $ do
      sniffDelimiter "a;b;c\n1;2;3\n" `shouldBe` ';'

    it "picks the tab" $ do
      sniffDelimiter "a\tb\tc\n1\t2\t3\n" `shouldBe` '\t'

    it "picks the pipe" $ do
      sniffDelimiter "a|b|c\n1|2|3\n" `shouldBe` '|'

    it "ignores commas inside quoted cells" $ do
      sniffDelimiter "a;b\n\"x,y,z\";2\n\"p,q,r\";3\n" `shouldBe` ';'

    it "falls back to a comma when nothing looks like a separator" $ do
      sniffDelimiter "just words\nmore words\n" `shouldBe` ','

-- ---------------------------------------------------------------------------

headerSpec :: Spec
headerSpec = do
  describe "finding the heading row" $ do
    it "finds the headings below title rows, and numbers rows as in the file" $ do
      let records =
            [ ["Statement of Values", "", ""]
            , ["Prepared for renewal", "", ""]
            , ["", "", ""]
            , ["Location Name", "Address", "Total Insured Value"]
            , ["Plant 1", "1 Main St", "100"]
            ]
      case buildRawTable records of
        Right table -> do
          rawTableHeaderRow table `shouldBe` 4
          map fst (rawTableRows table) `shouldBe` [5]
        Left problem -> expectationFailure (show problem)

    it "prefers the row matching the most known fields" $ do
      let records =
            [ ["Alpha", "Beta", "Gamma"]
            , ["Location Name", "Address", "City"]
            , ["Plant 1", "1 Main St", "Austin"]
            ]
      fmap rawTableHeaderRow (buildRawTable records) `shouldBe` Right 2

    it "keeps the earliest row on a tie" $ do
      let records =
            [ ["Foo", "Bar"]
            , ["Baz", "Qux"]
            , ["1", "2"]
            ]
      fmap rawTableHeaderRow (buildRawTable records) `shouldBe` Right 1

    it "drops unnamed columns and renames repeated ones" $ do
      let records =
            [ ["Location Name", "", "Unnamed: 2", "Notes", "Notes"]
            , ["Plant 1", "x", "y", "first", "second"]
            ]
      case buildRawTable records of
        Right table -> do
          rawTableColumns table `shouldBe` ["Location Name", "Notes", "Notes (2)"]
          map snd (rawTableRows table) `shouldBe` [[("Location Name", "Plant 1"), ("Notes", "first"), ("Notes (2)", "second")]]
        Left problem -> expectationFailure (show problem)

    it "pads short rows with empty cells" $ do
      let records = [["Location Name", "Address", "City"], ["Plant 1"]]
      case buildRawTable records of
        Right table -> map snd (rawTableRows table) `shouldBe` [[("Location Name", "Plant 1"), ("Address", ""), ("City", "")]]
        Left problem -> expectationFailure (show problem)

  describe "refusing files we cannot use" $ do
    it "refuses a file with no rows" $ do
      buildRawTable [] `shouldBe` Left EmptyFile
      buildRawTable [["", ""], [""]] `shouldBe` Left EmptyFile

    it "refuses a file where no row has two named columns" $ do
      buildRawTable [["Only one"], ["1"]] `shouldBe` Left NoHeaderRow

    it "refuses a file with headings but no locations" $ do
      buildRawTable [["Location Name", "Address"]] `shouldBe` Left NoDataRows

    it "refuses more than 150 columns" $ do
      let wide = [T.pack ("Col" ++ show index) | index <- [1 .. 151 :: Int]]
      buildRawTable [wide, wide] `shouldBe` Left TooManyColumns

    it "refuses more than 10,000 rows" $ do
      let rows = replicate 10001 ["Plant", "1 Main St"]
      buildRawTable (["Location Name", "Address"] : rows) `shouldBe` Left TooManyRows

    it "explains each refusal in plain words" $ do
      describeImportError NoDataRows `shouldBe` "No data rows were found below the header."
      describeImportError NoHeaderRow
        `shouldBe` "Could not find a header row with at least two named columns."
      describeImportError EmptyFile `shouldBe` "The workbook has no non-empty rows."
      describeImportError FileTooLarge `shouldBe` "The file is larger than 12 MB."
      describeImportError UnsupportedFileType `shouldBe` "Upload an .xls, .xlsx, or .csv spreadsheet."

-- ---------------------------------------------------------------------------

cleaningSpec :: Spec
cleaningSpec = do
  describe "cleanCell" $ do
    it "reads blank markers as missing" $ do
      forM_ ["", "  ", "n/a", "N/A", "na", "n.a.", "Not Available", "not provided", "Unknown", "-", "--"] $ \marker -> do
        cleanCell FieldBuildingValue marker `shouldBe` SovMissing

    it "reads money with symbols and commas" $ do
      cleanCell FieldBuildingValue "$1,250,000" `shouldBe` SovNumber 1250000

    it "reads accounting negatives" $ do
      cleanCell FieldBuildingValue "(1,000)" `shouldBe` SovNumber (-1000)

    it "keeps text such as TBC as text in a money column, so it can be flagged" $ do
      cleanCell FieldContents "TBC" `shouldBe` SovText "TBC"

    it "keeps text fields as trimmed text" $ do
      cleanCell FieldCity "  Austin " `shouldBe` SovText "Austin"

    it "reads year built as a number" $ do
      cleanCell FieldYearBuilt "1987" `shouldBe` SovNumber 1987

  describe "tidyPostalCode" $ do
    it "restores the leading zero of a ZIP that lost it" $ do
      tidyPostalCode "2101" `shouldBe` "02101"
      tidyPostalCode "501" `shouldBe` "00501"

    it "removes a spreadsheet's trailing .0" $ do
      tidyPostalCode "77002.0" `shouldBe` "77002"
      tidyPostalCode "2101.0" `shouldBe` "02101"

    it "leaves a full ZIP alone" $ do
      tidyPostalCode "77002" `shouldBe` "77002"

    it "leaves ZIP+4 and Canadian and UK codes alone" $ do
      tidyPostalCode "77002-1234" `shouldBe` "77002-1234"
      tidyPostalCode "M5V 2T6" `shouldBe` "M5V 2T6"
      tidyPostalCode "SW1A 1AA" `shouldBe` "SW1A 1AA"

    it "is applied to the postal code field only" $ do
      cleanCell FieldPostalCode "2101" `shouldBe` SovText "02101"
      cleanCell FieldCity "2101" `shouldBe` SovText "2101"

-- ---------------------------------------------------------------------------

totalRowSpec :: Spec
totalRowSpec = do
  describe "isTotalLabel" $ do
    it "recognises the usual labels" $ do
      forM_ ["Total", "TOTAL", "Totals", "Total:", "Grand Total", "grand  totals", "Sub-total", "Subtotal", "Sub total", "Subtotals", "Sum", "Total Texas"] $ \label -> do
        (label, isTotalLabel label) `shouldBe` (label, True)

    it "does not take words that merely start the same way" $ do
      forM_ ["Totalling", "Summary", "Summit Plant", "Subtle", "", "Plant 1"] $ \label -> do
        (label, isTotalLabel label) `shouldBe` (label, False)

    it "refuses a label longer than 40 characters" $ do
      isTotalLabel (T.append "Total " (T.replicate 40 "x")) `shouldBe` False

  describe "total and subtotal rows" $ do
    let header = "Location Name,Address,City,Total Insured Value\n"

    it "drops a labelled total row and reports which row it was" $ do
      imported <-
        importOrFail
          ( T.concat
              [ header
              , "Plant 1,1 Main St,Austin,100\n"
              , "Plant 2,2 Main St,Dallas,200\n"
              , "TOTAL,,,300\n"
              ]
          )
      rowNumbers imported `shouldBe` [2, 3]
      sovImportExcludedRows imported `shouldBe` [4]
      valueSummaryTiv (sovImportSummary imported) `shouldBe` Money 300

    it "drops an unlabelled row whose numbers equal the column sums" $ do
      imported <-
        importOrFail
          ( T.concat
              [ header
              , "Plant 1,1 Main St,Austin,100\n"
              , "Plant 2,2 Main St,Dallas,200\n"
              , "Grand figures,,,300\n"
              ]
          )
      -- "Grand figures" is not a total label, but the sum rule catches it.
      sovImportExcludedRows imported `shouldBe` [4]
      valueSummaryTiv (sovImportSummary imported) `shouldBe` Money 300

    it "needs two locations above before the sum rule applies" $ do
      imported <-
        importOrFail
          ( T.concat
              [ header
              , "Plant 1,1 Main St,Austin,100\n"
              , "Other,,,100\n"
              ]
          )
      sovImportExcludedRows imported `shouldBe` []
      rowNumbers imported `shouldBe` [2, 3]

    it "keeps a location named like a total when it has an address" $ do
      imported <-
        importOrFail
          ( T.concat
              [ header
              , "Total Loss Warehouse,9 Dock Rd,Houston,500\n"
              , "Plant 2,2 Main St,Dallas,200\n"
              ]
          )
      sovImportExcludedRows imported `shouldBe` []
      rowNumbers imported `shouldBe` [2, 3]

    it "removes nothing when the file has no address, city or postal column" $ do
      imported <-
        importOrFail
          ( T.concat
              [ "Location Name,Total Insured Value\n"
              , "Plant 1,100\n"
              , "Total,100\n"
              ]
          )
      sovImportExcludedRows imported `shouldBe` []
      rowNumbers imported `shouldBe` [2, 3]

-- ---------------------------------------------------------------------------

warningSpec :: Spec
warningSpec = do
  describe "location warnings" $ do
    it "flags a missing property name as an error" $ do
      imported <- importOrFail "Location Name,Address\n,1 Main St\n"
      case sovImportRows imported of
        [row] -> do
          let found = [w | w <- sovRowWarnings row, sovWarningField w == Just FieldPropertyName]
          map sovWarningSeverity found `shouldBe` [SeverityError]
        other -> expectationFailure ("expected one row, got " ++ show (length other))

    it "flags a missing address as a warning" $ do
      imported <- importOrFail "Location Name,Address\nPlant 1,\n"
      case sovImportRows imported of
        [row] -> do
          let found = [w | w <- sovRowWarnings row, sovWarningField w == Just FieldAddress]
          map sovWarningSeverity found `shouldBe` [SeverityWarning]
          map sovWarningMessage found `shouldBe` ["Address is missing; geocoding and location checks may not work."]
        other -> expectationFailure ("expected one row, got " ++ show (length other))

    it "has no identity warnings for a complete row" $ do
      imported <- importOrFail "Location Name,Address\nPlant 1,1 Main St\n"
      case sovImportRows imported of
        [row] -> sovRowWarnings row `shouldBe` []
        other -> expectationFailure ("expected one row, got " ++ show (length other))

  describe "importing with the broker's own mapping" $ do
    it "uses the corrected mapping instead of the suggestion" $ do
      let records = [["Site", "Value"], ["Plant 1", "1000"]]
      case buildRawTable records of
        Left problem -> expectationFailure (show problem)
        Right table -> do
          let mapping = Map.fromList [(FieldPropertyName, "Site"), (FieldBuildingValue, "Value")]
              imported = importWithMapping mapping table
          valueSummaryTiv (sovImportSummary imported) `shouldBe` Money 1000
          sovImportIgnoredColumns imported `shouldBe` []

    it "lists columns that matched nothing" $ do
      imported <- importOrFail "Location Name,Address,Mystery Column\nPlant 1,1 Main St,zzz\n"
      sovImportIgnoredColumns imported `shouldBe` ["Mystery Column"]

-- ---------------------------------------------------------------------------

bytesAndFilesSpec :: Spec
bytesAndFilesSpec = do
  describe "importSovBytes" $ do
    it "ignores a byte-order mark" $ do
      let bytes = BS.append (BS.pack [0xEF, 0xBB, 0xBF]) "Location Name,Address\nPlant 1,1 Main St\n"
      fmap (map sovRowSourceNumber . sovImportRows) (importSovBytes bytes) `shouldBe` Right [2]

    it "reads a Latin-1 file that is not valid UTF-8" $ do
      -- 0xE9 is "e with acute" in Latin-1 and is not valid UTF-8 on its own.
      let bytes = BS.append "Location Name,Address\nCaf" (BS.append (BS.pack [0xE9]) " Plant,1 Main St\n")
      case importSovBytes bytes of
        Right imported ->
          fmap (Map.lookup FieldPropertyName . sovRowValues) (sovImportRows imported)
            `shouldBe` [Just (SovText "Caf\233 Plant")]
        Left problem -> expectationFailure (show problem)

    it "refuses a file over 12 MB" $ do
      importSovBytes (BS.replicate (12 * 1024 * 1024 + 1) 0x61) `shouldBe'` FileTooLarge

  describe "importSovFile" $ do
    it "says Excel files are not read yet" $ do
      result <- importSovFile "anything.xlsx"
      result `shouldBe` Left ExcelNotYetSupported
      older <- importSovFile "anything.xls"
      older `shouldBe` Left ExcelNotYetSupported

    it "refuses other file types" $ do
      result <- importSovFile "notes.txt"
      result `shouldBe` Left UnsupportedFileType

    it "reports a missing .csv file instead of crashing" $ do
      temporaryFolder <- getTemporaryDirectory
      result <- importSovFile (temporaryFolder </> "no-such-schedule-file.csv")
      case result of
        Left (FileUnreadable _) -> return ()
        other -> expectationFailure ("expected FileUnreadable, got " ++ show other)
  where
    shouldBe' :: Either ImportError SovImport -> ImportError -> Expectation
    shouldBe' actual expected = actual `shouldBe` Left expected

-- ---------------------------------------------------------------------------

awkwardOne :: FilePath
awkwardOne = "Awkward 1 renamed headers and total row.csv"

-- | One line of test/fixtures/sov/golden.csv.
data GoldenRow = GoldenRow
  { goldenSource :: Text
  , goldenFile :: FilePath
  , goldenLocations :: Int
  , goldenTiv :: Integer
  }

-- | Read the golden table. It is generated from the specification's
-- Appendix B (and, for one file, an independent calculation outside Haskell).
readGoldenTable :: IO [GoldenRow]
readGoldenTable = do
  contents <- TIO.readFile (fixtureFolder </> "golden.csv")
  return [parseGolden line | line <- drop 1 (T.lines contents), not (T.null (T.strip line))]
  where
    parseGolden :: Text -> GoldenRow
    parseGolden line =
      case T.splitOn "," line of
        [source, file, locations, tiv] ->
          GoldenRow
            { goldenSource = source
            , goldenFile = T.unpack file
            , goldenLocations = read (T.unpack locations)
            , goldenTiv = read (T.unpack tiv)
            }
        _ -> error ("bad golden row: " ++ T.unpack line)

goldenSpec :: Spec
goldenSpec = do
  describe "sample schedules agree with Appendix B" $ do
    goldenRows <- runIO readGoldenTable

    it "has every Appendix B record that carries locations and TIV" $ do
      length [row | row <- goldenRows, "Appendix B #" `T.isPrefixOf` goldenSource row] `shouldBe` 45

    forM_ goldenRows $ \golden -> do
      it (T.unpack (goldenSource golden) ++ ": " ++ goldenFile golden) $ do
        result <- importSovFile (fixtureFolder </> goldenFile golden)
        case result of
          Left problem -> expectationFailure (T.unpack (describeImportError problem))
          Right imported -> do
            let summary = sovImportSummary imported
            valueSummaryLocationCount summary `shouldBe` goldenLocations golden
            valueSummaryTiv summary `shouldBe` Money (scientific (goldenTiv golden) 0)
            valueSummaryLocationsWithoutTiv summary `shouldBe` 0
            -- The renamed-headers file is tested separately below: its
            -- headings are deliberately not recognised until corrected.
            unless ("(awkward 1)" `T.isInfixOf` goldenSource golden) $ do
              [w | row <- sovImportRows imported, w <- sovRowWarnings row, sovWarningSeverity w == SeverityError]
                `shouldBe` []

  describe "the awkward schedules" $ do
    it "excludes the TOTAL row of the renamed-headers schedule (file row 8)" $ do
      result <- importSovFile (fixtureFolder </> awkwardOne)
      case result of
        Left problem -> expectationFailure (T.unpack (describeImportError problem))
        Right imported -> sovImportExcludedRows imported `shouldBe` [8]

    it "recognises Site Name, Buildings, M&E, Yr Built and Long without help" $ do
      result <- importSovFile (fixtureFolder </> awkwardOne)
      case result of
        Left problem -> expectationFailure (T.unpack (describeImportError problem))
        Right imported -> do
          let mapping = sovImportMapping imported
          Map.lookup FieldPropertyName mapping `shouldBe` Just "Site Name"
          Map.lookup FieldBuildingValue mapping `shouldBe` Just "Buildings"
          Map.lookup FieldMachineryEquipment mapping `shouldBe` Just "M&E"
          Map.lookup FieldYearBuilt mapping `shouldBe` Just "Yr Built"
          Map.lookup FieldLongitude mapping `shouldBe` Just "Long"

    it "imports with zero warnings, and the parts add up to the client's TIV" $ do
      result <- importSovFile (fixtureFolder </> awkwardOne)
      case result of
        Left problem -> expectationFailure (T.unpack (describeImportError problem))
        Right imported -> do
          let summary = sovImportSummary imported
          valueSummaryLocationCount summary `shouldBe` 6
          valueSummaryTiv summary `shouldBe` Money 67341000
          valueSummaryReconciliation summary `shouldBe` ReconciliationAgrees
          concatMap sovRowWarnings (sovImportRows imported) `shouldBe` []

    it "still lets the broker override the mapping, and warns about what is then missing" $ do
      contents <- TIO.readFile (fixtureFolder </> awkwardOne)
      case buildRawTable (parseCsv ',' contents) of
        Left problem -> expectationFailure (T.unpack (describeImportError problem))
        Right table -> do
          let withoutBuildings = Map.delete FieldBuildingValue (suggestMapping (rawTableColumns table))
              imported = importWithMapping withoutBuildings table
          -- Source TIV is still used, but the gap is visible, not hidden.
          valueSummaryTiv (sovImportSummary imported) `shouldBe` Money 67341000
          case valueSummaryReconciliation (sovImportSummary imported) of
            ReconciliationDiffers gap -> gap `shouldSatisfy` (> Money 0)
            other -> expectationFailure ("expected a gap, got " ++ show other)

    it "starts at row 4 when title rows sit above the headings" $ do
      result <- importSovFile (fixtureFolder </> "Awkward 3 title rows above the header.csv")
      case result of
        Left problem -> expectationFailure (T.unpack (describeImportError problem))
        Right imported -> sovImportHeaderRow imported `shouldBe` 4

    it "keeps locations whose postal code is blank" $ do
      result <- importSovFile (fixtureFolder </> "Awkward 2 no coordinates and missing postcodes.csv")
      case result of
        Left problem -> expectationFailure (T.unpack (describeImportError problem))
        Right imported -> do
          let blankPostcodes =
                [ row
                | row <- sovImportRows imported
                , Map.lookup FieldPostalCode (sovRowValues row) == Just SovMissing
                ]
          null blankPostcodes `shouldBe` False
