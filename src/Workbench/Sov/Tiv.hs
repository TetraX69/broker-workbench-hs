{-# LANGUAGE OverloadedStrings #-}

-- | Total Insured Value (TIV) for each location and for the whole schedule.
--
-- Insurance view: a location's TIV is made of three parts, and we keep them
-- apart because they are rated and underwritten differently:
--
-- > TIV = Building + BPP + BI/EE
--
-- * Building: building value, improvements and betterments, outdoor property.
--   (The client's own "Property Damage" column, if there is one.)
-- * BPP, Business Personal Property: contents, machinery and equipment,
--   stock, fine arts, vehicles.
-- * BI/EE: Business Income and Extra Expense. (The client's own "Time
--   Element" column, if there is one.)
--
-- Rules for incomplete schedules:
--
-- * A component column the client did not send at all counts as zero. A
--   schedule with no "Fine Arts" or "Vehicles" column is perfectly normal.
-- * A blank cell in a component column the client did send also counts as
--   zero, but it raises a warning so the broker can see it.
-- * A cell holding text that is not a number (for example "TBC") stops the
--   TIV being calculated for that location. We never guess a number.
-- * If the client supplies their own TIV column, we use it as given and then
--   check it against the components.
module Workbench.Sov.Tiv
  ( -- * One location
    BucketReading (..)
  , TivSource (..)
  , LocationValues (..)
  , calculateLocationValues
  , calculatedTotal
  , locationValueWarnings
    -- * The whole schedule
  , Reconciliation (..)
  , ValueSummary (..)
  , summariseValues
  ) where

import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Workbench.Money
import Workbench.Sov.Fields
import Workbench.Sov.Types

-- | What we could read for one of the three parts of a location's TIV.
data BucketReading
  = BucketNotSupplied
  -- ^ The client sent no column for this part at all.
  | BucketUnreadable
  -- ^ A column was sent, but a cell is text rather than a number.
  | BucketAmount Money
  deriving (Eq, Show)

-- | Where a location's TIV came from.
data TivSource
  = TivFromSource
  -- ^ The client's own TIV column.
  | TivFromComponents
  -- ^ Added up from Building + BPP + BI/EE.
  deriving (Eq, Show)

-- | The values of one location.
data LocationValues = LocationValues
  { locationBuilding :: BucketReading
  , locationBpp :: BucketReading
  , locationBiEe :: BucketReading
  , locationTiv :: Maybe Money
  , locationTivSource :: Maybe TivSource
  , locationBlankComponents :: [SovField]
  -- ^ Component columns that exist but were blank here, counted as zero.
  , locationUnreadableComponents :: [SovField]
  -- ^ Component columns that hold text instead of a number here.
  }
  deriving (Eq, Show)

-- | How one cell reads, for a column the client did send.
data CellReading
  = CellAmount Money
  | CellBlank
  | CellUnreadable

-- | Is this field one of the columns the client's file was mapped to?
isMapped :: ColumnMapping -> SovField -> Bool
isMapped mapping field = Map.member field mapping

-- | Read one cell as an amount, a blank, or something unreadable.
readCell :: SovRow -> SovField -> CellReading
readCell row field =
  case rowValue row field of
    SovNumber amount -> CellAmount (Money amount)
    SovMissing -> CellBlank
    SovText _ -> CellUnreadable

-- | The component columns of a group that the client actually sent.
mappedFieldsOf :: ColumnMapping -> [SovField] -> [SovField]
mappedFieldsOf mapping fields = filter (isMapped mapping) fields

-- | Add up one group of component columns. Columns not sent count as zero;
-- blank cells count as zero; text makes the whole group unreadable. If the
-- client sent none of the group's columns, the group is simply not supplied.
bucketFromComponents :: ColumnMapping -> SovRow -> [SovField] -> BucketReading
bucketFromComponents mapping row fields =
  let sent = mappedFieldsOf mapping fields
      readings = map (readCell row) sent
   in if null sent
        then BucketNotSupplied
        else
          if any isUnreadable readings
            then BucketUnreadable
            else BucketAmount (sumMoney [amount | CellAmount amount <- readings])

-- | The client's own total for a group (for example "Property Damage") wins
-- when the client sent it; otherwise add up the components.
bucketWithSourceTotal :: ColumnMapping -> SovRow -> Maybe SovField -> [SovField] -> BucketReading
bucketWithSourceTotal mapping row maybeTotalField componentFields =
  case maybeTotalField of
    Just totalField
      | isMapped mapping totalField ->
          case readCell row totalField of
            CellAmount amount -> BucketAmount amount
            _ -> BucketUnreadable
    _ -> bucketFromComponents mapping row componentFields

-- | True for a cell that holds text rather than a number.
isUnreadable :: CellReading -> Bool
isUnreadable CellUnreadable = True
isUnreadable _ = False

-- | Work out the three parts and the TIV for one location.
calculateLocationValues :: ColumnMapping -> SovRow -> LocationValues
calculateLocationValues mapping row =
  let building = bucketWithSourceTotal mapping row (Just FieldPropertyDamage) buildingFields
      bpp = bucketWithSourceTotal mapping row Nothing bppFields
      biEe = bucketWithSourceTotal mapping row (Just FieldTimeElement) biEeFields
      sentComponents = mappedFieldsOf mapping tivComponentFields
      blankComponents = [field | field <- sentComponents, isBlank (readCell row field)]
      unreadableComponents = [field | field <- sentComponents, isUnreadable (readCell row field)]
      (tiv, source) = chooseTiv mapping row building bpp biEe
   in LocationValues
        { locationBuilding = building
        , locationBpp = bpp
        , locationBiEe = biEe
        , locationTiv = tiv
        , locationTivSource = source
        , locationBlankComponents = blankComponents
        , locationUnreadableComponents = unreadableComponents
        }

-- | True for an empty cell.
isBlank :: CellReading -> Bool
isBlank CellBlank = True
isBlank _ = False

-- | Pick the location's TIV: the client's own TIV column if they sent one,
-- otherwise Building + BPP + BI/EE.
chooseTiv :: ColumnMapping -> SovRow -> BucketReading -> BucketReading -> BucketReading -> (Maybe Money, Maybe TivSource)
chooseTiv mapping row building bpp biEe
  | isMapped mapping FieldTiv =
      case readCell row FieldTiv of
        CellAmount amount -> (Just amount, Just TivFromSource)
        _ -> (Nothing, Nothing)
  | otherwise =
      case total of
        Just amount -> (Just amount, Just TivFromComponents)
        Nothing -> (Nothing, Nothing)
  where
    total :: Maybe Money
    total = totalOfBuckets [building, bpp, biEe]

-- | Add up the parts that were supplied. Nothing if a part is unreadable or
-- if no part was supplied at all.
totalOfBuckets :: [BucketReading] -> Maybe Money
totalOfBuckets buckets
  | any (== BucketUnreadable) buckets = Nothing
  | null amounts = Nothing
  | otherwise = Just (sumMoney amounts)
  where
    amounts :: [Money]
    amounts = [amount | BucketAmount amount <- buckets]

-- | Building + BPP + BI/EE for a location, whatever the client's own TIV
-- column says. Used to check the client's TIV.
calculatedTotal :: LocationValues -> Maybe Money
calculatedTotal values =
  totalOfBuckets [locationBuilding values, locationBpp values, locationBiEe values]

-- | The tolerance used when checking a client's total against the parts.
oneCent :: Money
oneCent = Money (0.01)

-- | Notes for the broker about the values on one location.
locationValueWarnings :: ColumnMapping -> SovRow -> [SovWarning]
locationValueWarnings mapping row =
  concat
    [ blankWarnings
    , unreadableWarnings
    , propertyDamageWarnings
    , timeElementWarnings
    , tivWarnings
    ]
  where
    values :: LocationValues
    values = calculateLocationValues mapping row

    blankWarnings :: [SovWarning]
    blankWarnings =
      [ warning (Just field) (T.append (fieldLabel field) " is blank; it has been counted as zero.")
      | field <- locationBlankComponents values
      ]

    unreadableWarnings :: [SovWarning]
    unreadableWarnings =
      [ warning
          (Just field)
          (T.append (fieldLabel field) " is not a number, so TIV cannot be calculated from the components for this location.")
      | field <- locationUnreadableComponents values
      ]

    propertyDamageWarnings :: [SovWarning]
    propertyDamageWarnings =
      sourceTotalWarnings
        FieldPropertyDamage
        buildingFields
        "Source Property Damage does not equal the sum of its building components."

    timeElementWarnings :: [SovWarning]
    timeElementWarnings =
      sourceTotalWarnings
        FieldTimeElement
        biEeFields
        "Source Time Element does not equal Business Interruption plus Extra Expense."

    -- The client's own subtotal must agree with its components, but only
    -- when every component the client sent is a real number.
    sourceTotalWarnings :: SovField -> [SovField] -> Text -> [SovWarning]
    sourceTotalWarnings totalField componentFields message =
      case (isMapped mapping totalField, readCell row totalField) of
        (True, CellAmount sourceTotal) ->
          case bucketFromComponents mapping row componentFields of
            BucketAmount fromComponents
              | all (isAmountCell . readCell row) (mappedFieldsOf mapping componentFields)
              , not (isWithinTolerance oneCent sourceTotal fromComponents) ->
                  [warningOnBreakdown message]
            _ -> []
        _ -> []

    tivWarnings :: [SovWarning]
    tivWarnings =
      case (isMapped mapping FieldTiv, readCell row FieldTiv) of
        (True, CellAmount sourceTiv) -> checkSourceTiv sourceTiv
        (True, _) -> [warning (Just FieldTiv) "TIV is blank or is not a number for this location."]
        _ -> []

    checkSourceTiv :: Money -> [SovWarning]
    checkSourceTiv sourceTiv =
      case calculatedTotal values of
        Just fromComponents
          | not (isWithinTolerance oneCent sourceTiv fromComponents) ->
              [warningOnBreakdown (T.append mismatchMessage notFoundNote)]
        Just _ -> []
        Nothing
          | any (== BucketUnreadable) [locationBuilding values, locationBpp values, locationBiEe values] ->
              [warningOnBreakdown "TIV is available, but the split into Building, BPP and BI/EE cannot be checked because a component is not a number."]
          | otherwise -> []

    mismatchMessage :: Text
    mismatchMessage =
      "Source TIV does not equal Building + BPP + BI/EE; review the difference."

    -- When the check fails, say which component columns were not found,
    -- because that is the most likely reason.
    notFoundNote :: Text
    notFoundNote =
      let missing = [field | field <- tivComponentFields, not (isMapped mapping field)]
       in if null missing
            then ""
            else
              T.append
                " Columns not found (counted as zero): "
                (T.append (T.intercalate ", " (map fieldLabel missing)) ".")

    isAmountCell :: CellReading -> Bool
    isAmountCell (CellAmount _) = True
    isAmountCell _ = False

    warning :: Maybe SovField -> Text -> SovWarning
    warning field message =
      SovWarning
        { sovWarningField = field
        , sovWarningSeverity = SeverityWarning
        , sovWarningMessage = message
        }

    warningOnBreakdown :: Text -> SovWarning
    warningOnBreakdown message = warning Nothing message

-- | Does the client's own TIV agree with Building + BPP + BI/EE across the
-- whole schedule?
data Reconciliation
  = ReconciliationNotPossible
  -- ^ No location has both a client TIV and components to compare with.
  | ReconciliationAgrees
  | ReconciliationDiffers Money
  -- ^ The client's total minus our calculated total.
  deriving (Eq, Show)

-- | Totals for the whole schedule. Each total is kept separate from the
-- location figures it is built from.
data ValueSummary = ValueSummary
  { valueSummaryLocationCount :: Int
  , valueSummaryTiv :: Money
  -- ^ The sum of the TIV of every location that has one.
  , valueSummaryLocationsWithoutTiv :: Int
  -- ^ Locations left out of the total because no TIV could be worked out.
  , valueSummaryBuilding :: Maybe Money
  , valueSummaryBpp :: Maybe Money
  , valueSummaryBiEe :: Maybe Money
  , valueSummaryUnmappedComponents :: [SovField]
  -- ^ Component columns the client did not send; counted as zero.
  , valueSummaryReconciliation :: Reconciliation
  }
  deriving (Eq, Show)

-- | Add up the schedule. Total or subtotal rows must already have been
-- removed (see "Workbench.Sov.Import"), so nothing is counted twice.
summariseValues :: ColumnMapping -> [SovRow] -> ValueSummary
summariseValues mapping rows =
  ValueSummary
    { valueSummaryLocationCount = length rows
    , valueSummaryTiv = sumMoney (mapMaybe locationTiv allValues)
    , valueSummaryLocationsWithoutTiv = length [() | values <- allValues, locationTiv values == Nothing]
    , valueSummaryBuilding = sumOfBucket locationBuilding
    , valueSummaryBpp = sumOfBucket locationBpp
    , valueSummaryBiEe = sumOfBucket locationBiEe
    , valueSummaryUnmappedComponents = [field | field <- tivComponentFields, not (isMapped mapping field)]
    , valueSummaryReconciliation = reconcile allValues
    }
  where
    allValues :: [LocationValues]
    allValues = map (calculateLocationValues mapping) rows

    sumOfBucket :: (LocationValues -> BucketReading) -> Maybe Money
    sumOfBucket pick =
      case [amount | BucketAmount amount <- map pick allValues] of
        [] -> Nothing
        amounts -> Just (sumMoney amounts)

-- | Compare the client's TIV with Building + BPP + BI/EE over every location
-- where both exist.
reconcile :: [LocationValues] -> Reconciliation
reconcile allValues =
  case comparable of
    [] -> ReconciliationNotPossible
    _ ->
      let clientTotal = sumMoney (map fst comparable)
          ourTotal = sumMoney (map snd comparable)
       in if isWithinTolerance oneCent clientTotal ourTotal
            then ReconciliationAgrees
            else ReconciliationDiffers (subtractMoney clientTotal ourTotal)
  where
    comparable :: [(Money, Money)]
    comparable = mapMaybe pairFor allValues

    pairFor :: LocationValues -> Maybe (Money, Money)
    pairFor values =
      case (locationTivSource values, locationTiv values, calculatedTotal values) of
        (Just TivFromSource, Just clientTiv, Just ours) -> Just (clientTiv, ours)
        _ -> Nothing
