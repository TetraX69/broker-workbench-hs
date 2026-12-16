{-# LANGUAGE OverloadedStrings #-}

-- | Golden tests: the engine against the UAT book (Appendices B and C).
--
-- Insurance view: the UAT book is a set of placements that were worked by
-- hand. If the engine disagrees with it on programme limit, premium placed
-- or a carrier's signed share, the engine is wrong until proven otherwise.
module PlacementGoldenSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (Day, fromGregorian)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Pricing
import Workbench.Signing
import Workbench.Sov.Import (parseCsv)

today :: Day
today = fromGregorian 2026 12 15

-- | Read a CSV fixture as a header-keyed list of rows.
readTable :: FilePath -> IO [Map.Map Text Text]
readTable path = do
  contents <- TIO.readFile path
  case parseCsv ',' contents of
    [] -> pure []
    header : body -> do
      let keep = filter (\row -> any (not . T.null . T.strip) row) body
      pure [Map.fromList (zip header row) | row <- keep]

field :: Text -> Map.Map Text Text -> Text
field name row = T.strip (Map.findWithDefault "" name row)

decimalField :: Text -> Map.Map Text Text -> Maybe Scientific
decimalField name row = parseDecimal (field name row)

-- | Build the layers of one record from its MRC rows.
layersOf :: [Map.Map Text Text] -> [Layer]
layersOf mrcRows = mapMaybe layerFrom mrcRows
  where
    layerFrom :: Map.Map Text Text -> Maybe Layer
    layerFrom row = do
      kind <- parseLayerType (field "Layer type" row)
      limit <- decimalField "Limit" row
      attachment <- decimalField "Attachment" row
      case mkLayer kind (Money limit) (Money attachment) of
        Right layer -> Just layer
        Left _ -> Nothing

-- | The MRC id of a line: the Line ID up to "-L".
mrcIdOfLine :: Map.Map Text Text -> Text
mrcIdOfLine row = fst (T.breakOn "-L" (field "Line ID" row))

-- | Lines that really sit on an MRC (have a Line ID and a live status).
realLines :: [Map.Map Text Text] -> [Map.Map Text Text]
realLines = filter isReal
  where
    isReal :: Map.Map Text Text -> Bool
    isReal row =
      not (T.null (field "Line ID" row))
        && field "Status" row `elem` ["Written", "Signed", "Bound", "NTU"]
        && field "Lead / Follow" row /= "Lead (last year)"

roleOf :: Map.Map Text Text -> LineRole
roleOf row = if field "Lead / Follow" row == "Lead" then LeadLine else FollowLine

-- | A line with its written share, marked NTU where the book says so.
baseLine :: Map.Map Text Text -> Line
baseLine row =
  let written = maybe 0 id (decimalField "Written (%)" row)
      line = unwrap (mkLine (field "Market" row) (roleOf row) (Percent written))
   in if field "Status" row == "NTU" then markNotTakenUp line else line

-- | A line carrying the signed share recorded in the book.
recordedLine :: Map.Map Text Text -> Line
recordedLine row =
  let line = baseLine row
   in case decimalField "Signed (%)" row of
        Just share | field "Status" row /= "NTU" -> unwrap (setSignedShare False (Percent share) line)
        _ -> line

spec :: Spec
spec = do
  describe "Appendix B: layers and programme limit" $ do
    it "matches the programme limit and layer count of every record" $ do
      mrcs <- readTable "test/fixtures/placement/MRCs.csv"
      golden <- readTable "test/fixtures/placement/golden.csv"
      length golden `shouldBe` 40
      mapM_
        ( \goldenRow -> do
            let record = field "record" goldenRow
                layers = layersOf (filter (\row -> field "Record" row == record) mrcs)
            (record, length layers)
              `shouldBe` (record, maybe 0 round (decimalField "layers" goldenRow :: Maybe Scientific))
            (record, fmap Money (decimalField "programme_limit" goldenRow))
              `shouldBe` (record, Just (programmeLimit layers))
        )
        golden

  describe "Appendix B: premium placed" $ do
    it "matches every Final record, and carriers add up to the MRC" $ do
      mrcs <- readTable "test/fixtures/placement/MRCs.csv"
      linesTable <- readTable "test/fixtures/placement/Lines.csv"
      golden <- readTable "test/fixtures/placement/golden.csv"
      let withPlaced = filter (\row -> not (T.null (field "premium_placed" row))) golden
      length withPlaced `shouldBe` 17
      mapM_
        ( \goldenRow -> do
            let record = field "record" goldenRow
                recordMrcs = filter (\row -> field "Record" row == record) mrcs
                placements = mapMaybe (placementFor linesTable) recordMrcs
            Just (premiumPlaced placements)
              `shouldBe` fmap Money (decimalField "premium_placed" goldenRow)
            mapM_
              ( \placement ->
                  sumMoney (map lineSharePremium (mrcPlacementLines placement))
                    `shouldBe` mrcPlacementPremiumPlaced placement
              )
              placements
        )
        withPlaced

  describe "Appendix C: pro-rata signing" $ do
    it "reproduces the recorded signed share of every line (46 MRCs)" $ do
      mrcs <- readTable "test/fixtures/placement/MRCs.csv"
      linesTable <- readTable "test/fixtures/placement/Lines.csv"
      let ordered = filter (\row -> not (T.null (field "Order (%)" row))) mrcs
      length ordered `shouldBe` 46
      mapM_
        ( \mrcRow -> do
            let mrcId = field "MRC ID" mrcRow
                rows = filter (\row -> mrcIdOfLine row == mrcId) (realLines linesTable)
                start = map (handSigned mrcId) rows
                orderPercent = unwrap (mkOrder (maybe 100 id (decimalField "Order (%)" mrcRow)))
                signed = unwrap (signProRata today orderPercent start)
                pairs = zip rows signed
            mapM_
              ( \(row, line) ->
                  case decimalField "Signed (%)" row of
                    Just recorded
                      | field "Status" row /= "NTU" ->
                          (mrcId, field "Line ID" row, lineSigned line)
                            `shouldBe` (mrcId, field "Line ID" row, Percent recorded)
                    _ -> pure ()
              )
              pairs
        )
        ordered
  where
    -- The UAT book records no "signed by hand" flags, but record #628's
    -- lead was clearly typed at 30%: the other four are pro rata of the
    -- remaining 70%. Pure pro rata would give 26.6666 to the lead.
    handSigned :: Text -> Map.Map Text Text -> Line
    handSigned mrcId row =
      let line = baseLine row
       in if mrcId == "SC-000028-P01-M01" && roleOf row == LeadLine
            then unwrap (signByHand today (Percent 30) line)
            else line

    placementFor :: [Map.Map Text Text] -> Map.Map Text Text -> Maybe MrcPlacement
    placementFor linesTable mrcRow = do
      premium <- decimalField "Gross premium (100%)" mrcRow
      brokerage <- decimalField "Brokerage (%)" mrcRow
      let mrcId = field "MRC ID" mrcRow
          rows = filter (\row -> mrcIdOfLine row == mrcId) (realLines linesTable)
      terms <- either (const Nothing) Just (mkMrcTerms (Money premium) (Percent brokerage))
      Just (placeMrc terms (map recordedLine rows))
