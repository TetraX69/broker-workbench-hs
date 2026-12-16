{-# LANGUAGE OverloadedStrings #-}

-- | Tests for TIV = Building + BPP + BI/EE, and for the rule that columns a
-- client did not send count as zero instead of wiping out the total.
module Sov.TivSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec
import Workbench.Money
import Workbench.Sov.Fields
import Workbench.Sov.Tiv
import Workbench.Sov.Types

-- | A mapping in which each listed field has a column (named after its label).
mappingFor :: [SovField] -> ColumnMapping
mappingFor fields = Map.fromList [(field, fieldLabel field) | field <- fields]

-- | A location with the given cleaned values.
rowOf :: [(SovField, SovValue)] -> SovRow
rowOf values =
  SovRow
    { sovRowSourceNumber = 2
    , sovRowValues = Map.fromList values
    , sovRowWarnings = []
    }

amount :: Integer -> SovValue
amount value = SovNumber (fromInteger value)

severities :: [SovWarning] -> [Severity]
severities = map sovWarningSeverity

spec :: Spec
spec = do
  describe "columns the client did not send count as zero" $ do
    -- The prototype returned no TIV unless all seven parts, including fine
    -- arts and vehicles, were numbers. That was a defect and is not ported.
    let mapping = mappingFor [FieldBuildingValue, FieldContents, FieldBusinessIncome]
        row =
          rowOf
            [ (FieldBuildingValue, amount 5000000)
            , (FieldContents, amount 1000000)
            , (FieldBusinessIncome, amount 500000)
            ]
        values = calculateLocationValues mapping row

    it "still gives a TIV with no fine arts or vehicle columns" $ do
      locationTiv values `shouldBe` Just (Money 6500000)

    it "says the TIV came from the components" $ do
      locationTivSource values `shouldBe` Just TivFromComponents

    it "gives the three parts: Building, BPP, BI/EE" $ do
      locationBuilding values `shouldBe` BucketAmount (Money 5000000)
      locationBpp values `shouldBe` BucketAmount (Money 1000000)
      locationBiEe values `shouldBe` BucketAmount (Money 500000)

    it "raises no warning for columns that were never sent" $ do
      locationValueWarnings mapping row `shouldBe` []

    it "lists the unsent component columns in the schedule summary" $ do
      let summary = summariseValues mapping [row]
      FieldFineArts `elem` valueSummaryUnmappedComponents summary `shouldBe` True
      FieldVehicleFleet `elem` valueSummaryUnmappedComponents summary `shouldBe` True
      FieldContents `elem` valueSummaryUnmappedComponents summary `shouldBe` False

  describe "a part with no columns at all" $ do
    it "is reported as not supplied, and the TIV is the parts that exist" $ do
      let mapping = mappingFor [FieldBuildingValue]
          values = calculateLocationValues mapping (rowOf [(FieldBuildingValue, amount 2000000)])
      locationBpp values `shouldBe` BucketNotSupplied
      locationBiEe values `shouldBe` BucketNotSupplied
      locationTiv values `shouldBe` Just (Money 2000000)

    it "gives no TIV when there are no value columns at all" $ do
      let values = calculateLocationValues Map.empty (rowOf [])
      locationTiv values `shouldBe` Nothing

  describe "a blank cell in a column the client did send" $ do
    let mapping = mappingFor [FieldBuildingValue, FieldFineArts]
        row = rowOf [(FieldBuildingValue, amount 3000000), (FieldFineArts, SovMissing)]

    it "counts as zero" $ do
      locationTiv (calculateLocationValues mapping row) `shouldBe` Just (Money 3000000)

    it "is flagged with a visible warning on that field" $ do
      let warnings = locationValueWarnings mapping row
      map sovWarningField warnings `shouldBe` [Just FieldFineArts]
      severities warnings `shouldBe` [SeverityWarning]

  describe "text such as TBC in a value column" $ do
    let mapping = mappingFor [FieldBuildingValue, FieldContents]
        row = rowOf [(FieldBuildingValue, amount 3000000), (FieldContents, SovText "TBC")]

    it "stops the TIV being calculated, rather than guessing" $ do
      locationTiv (calculateLocationValues mapping row) `shouldBe` Nothing

    it "warns on that field" $ do
      map sovWarningField (locationValueWarnings mapping row) `shouldBe` [Just FieldContents]

    it "leaves that location out of the schedule total and counts it" $ do
      let good = rowOf [(FieldBuildingValue, amount 1000000), (FieldContents, amount 500000)]
          summary = summariseValues mapping [good, row]
      valueSummaryTiv summary `shouldBe` Money 1500000
      valueSummaryLocationsWithoutTiv summary `shouldBe` 1
      valueSummaryLocationCount summary `shouldBe` 2

  describe "the client's own TIV column" $ do
    let mapping = mappingFor [FieldBuildingValue, FieldContents, FieldTiv]

    it "is used as given" $ do
      let row = rowOf [(FieldBuildingValue, amount 1000000), (FieldContents, amount 500000), (FieldTiv, amount 1500000)]
          values = calculateLocationValues mapping row
      locationTiv values `shouldBe` Just (Money 1500000)
      locationTivSource values `shouldBe` Just TivFromSource

    it "raises no warning when it agrees with the parts" $ do
      let row = rowOf [(FieldBuildingValue, amount 1000000), (FieldContents, amount 500000), (FieldTiv, amount 1500000)]
      locationValueWarnings mapping row `shouldBe` []

    it "warns when it disagrees with the parts" $ do
      let row = rowOf [(FieldBuildingValue, amount 1000000), (FieldContents, amount 500000), (FieldTiv, amount 1600000)]
      severities (locationValueWarnings mapping row) `shouldBe` [SeverityWarning]

    it "names the unsent columns in that warning, the likely reason for a gap" $ do
      let row = rowOf [(FieldBuildingValue, amount 1000000), (FieldContents, amount 500000), (FieldTiv, amount 1600000)]
          messages = map sovWarningMessage (locationValueWarnings mapping row)
      length messages `shouldBe` 1
      any (\message -> fieldLabel FieldFineArts `isInside` message) messages `shouldBe` True

    it "gives no TIV, with a warning, when the client's TIV cell is blank" $ do
      let row = rowOf [(FieldBuildingValue, amount 1000000), (FieldContents, amount 500000), (FieldTiv, SovMissing)]
      locationTiv (calculateLocationValues mapping row) `shouldBe` Nothing
      severities (locationValueWarnings mapping row) `shouldBe` [SeverityWarning]

  describe "the client's own Property Damage and Time Element subtotals" $ do
    let mapping = mappingFor [FieldBuildingValue, FieldImprovementsBetterments, FieldPropertyDamage]

    it "is used as the Building part when sent" $ do
      let row =
            rowOf
              [ (FieldBuildingValue, amount 1000000)
              , (FieldImprovementsBetterments, amount 100000)
              , (FieldPropertyDamage, amount 1100000)
              ]
      locationBuilding (calculateLocationValues mapping row) `shouldBe` BucketAmount (Money 1100000)
      locationValueWarnings mapping row `shouldBe` []

    it "warns when the subtotal does not equal its components" $ do
      let row =
            rowOf
              [ (FieldBuildingValue, amount 1000000)
              , (FieldImprovementsBetterments, amount 100000)
              , (FieldPropertyDamage, amount 1200000)
              ]
      severities (locationValueWarnings mapping row) `shouldBe` [SeverityWarning]

  describe "schedule summary" $ do
    let mapping = mappingFor [FieldBuildingValue, FieldContents, FieldBusinessIncome, FieldTiv]
        rowA = rowOf [(FieldBuildingValue, amount 1000000), (FieldContents, amount 200000), (FieldBusinessIncome, amount 300000), (FieldTiv, amount 1500000)]
        rowB = rowOf [(FieldBuildingValue, amount 2000000), (FieldContents, amount 400000), (FieldBusinessIncome, amount 600000), (FieldTiv, amount 3000000)]

    it "adds each part and the TIV across locations" $ do
      let summary = summariseValues mapping [rowA, rowB]
      valueSummaryLocationCount summary `shouldBe` 2
      valueSummaryTiv summary `shouldBe` Money 4500000
      valueSummaryBuilding summary `shouldBe` Just (Money 3000000)
      valueSummaryBpp summary `shouldBe` Just (Money 600000)
      valueSummaryBiEe summary `shouldBe` Just (Money 900000)

    it "reconciles the client's TIV with the parts when they agree" $ do
      valueSummaryReconciliation (summariseValues mapping [rowA, rowB]) `shouldBe` ReconciliationAgrees

    it "reports the difference when they do not" $ do
      let rowC = rowOf [(FieldBuildingValue, amount 1000000), (FieldTiv, amount 1250000)]
      valueSummaryReconciliation (summariseValues mapping [rowC])
        `shouldBe` ReconciliationDiffers (Money 250000)

    it "cannot reconcile when the client sent no TIV column" $ do
      let noTivMapping = mappingFor [FieldBuildingValue, FieldContents]
      valueSummaryReconciliation (summariseValues noTivMapping [rowA])
        `shouldBe` ReconciliationNotPossible

    it "reports no building total when no building column exists" $ do
      let summary = summariseValues (mappingFor [FieldContents]) [rowOf [(FieldContents, amount 10)]]
      valueSummaryBuilding summary `shouldBe` Nothing

-- | Is the first text found inside the second?
isInside :: Text -> Text -> Bool
isInside needle haystack = needle `T.isInfixOf` haystack
