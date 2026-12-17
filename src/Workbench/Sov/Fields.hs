{-# LANGUAGE OverloadedStrings #-}

-- | The columns of a Statement of Values (SOV) that the workbench understands.
--
-- Insurance view: clients send schedules in every shape. One calls the column
-- "Location ZIP", another "Postal Code". This module lists the fields the
-- workbench cares about, the alternative names each one is known by, and
-- which columns make up the three parts of a location's TIV:
--
-- * Building (building, improvements and betterments, outdoor property)
-- * BPP - Business Personal Property (contents, machinery and equipment,
--   stock, fine arts, vehicles)
-- * BI/EE - Business Income and Extra Expense
module Workbench.Sov.Fields
  ( -- * Fields
    SovField (..)
  , FieldKind (..)
  , allSovFields
  , fieldKey
  , fieldLabel
  , fieldKind
    -- * TIV components
  , buildingFields
  , bppFields
  , biEeFields
  , tivComponentFields
    -- * Matching source columns to fields
  , ColumnMapping
  , normaliseHeader
  , fieldForHeader
  , headerScore
  , suggestMapping
  ) where

import Data.Char (isAsciiLower, isDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Every field on the schedule that the workbench can hold.
data SovField
  = FieldPropertyNumber
  | FieldPropertyName
  | FieldOwnershipEntity
  | FieldAddress
  | FieldCity
  | FieldState
  | FieldCounty
  | FieldPostalCode
  | FieldCountry
  | FieldLatitude
  | FieldLongitude
  | FieldCurrency
  | FieldOccupancy
  | FieldConstructionAsProvided
  | FieldConstructionType
  | FieldYearBuilt
  | FieldYearUpgrade
  | FieldFloorArea
  | FieldStoreys
  | FieldRoofTypeYear
  | FieldWallCladding
  | FieldSprinklered
  | FieldFireAlarm
  | FieldSecurityAlarm
  | FieldPublicProtectionClass
  | FieldBuildingValue
  | FieldImprovementsBetterments
  | FieldMachineryEquipment
  | FieldContents
  | FieldStockInventory
  | FieldOutdoorProperty
  | FieldFineArts
  | FieldVehicleFleet
  | FieldBusinessIncome
  | FieldExtraExpense
  | FieldDeductible
  | FieldLocationLimit
  | FieldPropertyDamage
  | FieldTimeElement
  | FieldTiv
  | FieldFloodZone
  | FieldDistanceToCoast
  | FieldEarthquakeZone
  | FieldWindHailZone
  | FieldNotes
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What sort of value a field holds, which decides how a cell is cleaned.
data FieldKind
  = MoneyKind
  | NumberKind
  | TextKind
  deriving (Eq, Show)

-- | Everything we know about one field.
data FieldDefinition = FieldDefinition
  { fieldDefinitionKey :: Text
  , fieldDefinitionLabel :: Text
  , fieldDefinitionKind :: FieldKind
  , fieldDefinitionAliases :: [Text]
  }

-- | All the fields, in schedule order.
allSovFields :: [SovField]
allSovFields = [minBound .. maxBound]

-- | The short internal name of a field, for example @building_value@.
fieldKey :: SovField -> Text
fieldKey = fieldDefinitionKey . fieldDefinition

-- | The name shown to the broker, for example @Building value@.
fieldLabel :: SovField -> Text
fieldLabel = fieldDefinitionLabel . fieldDefinition

-- | Whether the field is an amount of money, another number, or text.
fieldKind :: SovField -> FieldKind
fieldKind = fieldDefinitionKind . fieldDefinition

-- | The columns that make up the Building part of TIV.
buildingFields :: [SovField]
buildingFields =
  [FieldBuildingValue, FieldImprovementsBetterments, FieldOutdoorProperty]

-- | The columns that make up the BPP (Business Personal Property) part of TIV.
bppFields :: [SovField]
bppFields =
  [ FieldContents
  , FieldMachineryEquipment
  , FieldStockInventory
  , FieldFineArts
  , FieldVehicleFleet
  ]

-- | The columns that make up the Business Income / Extra Expense part of TIV.
biEeFields :: [SovField]
biEeFields = [FieldBusinessIncome, FieldExtraExpense]

-- | All ten component columns.
tivComponentFields :: [SovField]
tivComponentFields = buildingFields ++ bppFields ++ biEeFields

-- | Describe one field. Aliases are the other headings clients commonly use.
fieldDefinition :: SovField -> FieldDefinition
fieldDefinition field =
  case field of
    FieldPropertyNumber ->
      define "property_number" "Property number" NumberKind
        ["Property ID", "Location ID", "Building ID", "SOV Number"]
    FieldPropertyName ->
      define "property_name" "Property name" TextKind
        ["Location Name", "Location", "Building Name", "Insured Location", "Site Name"]
    FieldOwnershipEntity ->
      define "ownership_entity" "Ownership entity" TextKind
        [ "Named Insured / Ownership Entity"
        , "Named Insured"
        , "Ownership Entity"
        , "Owner"
        , "Insured Entity"
        ]
    FieldAddress ->
      define "address" "Address" TextKind
        ["Main Location Address", "Location Address", "Street Address", "Address Line 1"]
    FieldCity -> define "city" "City" TextKind ["Location City"]
    FieldState ->
      define "state" "State / province" TextKind ["Location State", "State", "Province"]
    FieldCounty -> define "county" "County" TextKind ["Location County"]
    FieldPostalCode ->
      define "postal_code" "ZIP / postal code" TextKind
        ["Location ZIP", "ZIP", "Zip Code", "Postal Code", "ZIP Code"]
    FieldCountry -> define "country" "Country" TextKind ["Country Code"]
    FieldLatitude -> define "latitude" "Latitude" NumberKind ["Lat"]
    FieldLongitude -> define "longitude" "Longitude" NumberKind ["Lon", "Lng", "Long"]
    FieldCurrency -> define "currency" "Currency" TextKind ["Currency Code"]
    FieldOccupancy ->
      define "occupancy" "Occupancy" TextKind
        ["Occupancy Type", "Building Occupancy", "Use"]
    FieldConstructionAsProvided ->
      define "construction_as_provided" "Construction type (as provided)" TextKind
        [ "ISO Construction Type"
        , "Construction Type"
        , "Construction Class"
        , "Construction Type (Raw)"
        ]
    FieldConstructionType ->
      define "construction_type" "Construction type" TextKind
        ["Construction Type (Normalized)", "Normalized Construction Type"]
    FieldYearBuilt -> define "year_built" "Year built" NumberKind ["Year of Construction", "Yr Built"]
    FieldYearUpgrade ->
      define "year_upgrade" "Year of last major upgrade" NumberKind
        ["Year Updated", "Year Renovated", "Year of Renovation"]
    FieldFloorArea ->
      define "floor_area" "Floor area (sq ft)" NumberKind
        [ "Total Sq Ft"
        , "Total Square Feet"
        , "Total Square Footage"
        , "Floor Area"
        , "Building Area"
        ]
    FieldStoreys ->
      define "storeys" "Number of storeys" NumberKind
        ["# of Stories", "Stories", "Number of Stories", "Number of Floors"]
    FieldRoofTypeYear ->
      define "roof_type_year" "Roof type / year" TextKind
        ["Roof Type", "Roof Year", "Roof Covering / Year"]
    FieldWallCladding ->
      define "wall_cladding" "Wall / cladding type" TextKind
        ["Wall Type", "Cladding", "Exterior Wall"]
    FieldSprinklered ->
      define "sprinklered" "Sprinklered" NumberKind
        ["% Sprinklered", "Sprinkler Percentage", "Sprinklered Percentage"]
    FieldFireAlarm -> define "fire_alarm" "Fire alarm" TextKind ["Fire Alarm System"]
    FieldSecurityAlarm ->
      define "security_alarm" "Security alarm" TextKind ["Burglar Alarm", "Intrusion Alarm"]
    FieldPublicProtectionClass ->
      define "ppc" "Public protection class (PPC)" TextKind ["PPC", "Public Protection Class"]
    FieldBuildingValue ->
      define "building_value" "Building value" MoneyKind
        ["Building Value", "Building Limit", "Building Replacement Cost", "Buildings"]
    FieldImprovementsBetterments ->
      define "improvements_betterments" "Improvements & betterments" MoneyKind
        ["Improvements and Betterments", "Improvements & Betterments", "Tenant Improvements"]
    FieldMachineryEquipment ->
      define "machinery_equipment" "Machinery & equipment" MoneyKind
        ["Machinery and Equipment", "Machinery & Equipment", "Equipment Value", "M&E"]
    FieldContents ->
      define "contents" "Furniture, fixtures & other contents" MoneyKind
        ["Contents", "Furniture Fixtures and Equipment", "FF&E", "Contents Value"]
    FieldStockInventory ->
      define "stock_inventory" "Stock / inventory" MoneyKind
        ["Stock", "Inventory", "Stock / Inventory"]
    FieldOutdoorProperty ->
      define "outdoor_property" "Outdoor property" MoneyKind
        ["Outdoor Property", "Outdoor Improvements"]
    FieldFineArts ->
      define "fine_arts" "Fine arts & valuables" MoneyKind
        ["Fine Arts", "Fine Arts and Valuables", "Valuables"]
    FieldVehicleFleet ->
      define "vehicle_fleet" "Vehicles / fleet" MoneyKind
        [ "Vehicle Value"
        , "Vehicles Value"
        , "Fleet Value"
        , "Vehicle Fleet Value"
        , "Vehicles / Fleet Value"
        , "Automobile Value"
        , "Motor Vehicle Value"
        , "Scheduled Vehicle Value"
        ]
    FieldBusinessIncome ->
      define "business_income" "Business income (BI)" MoneyKind
        ["Business Income", "Business Income Value", "Business Interruption", "Rents / BI", "Rental Income", "BI Limit"]
    FieldExtraExpense ->
      define "extra_expense" "Extra expense" MoneyKind ["Extra Expense", "Extra Expense Limit"]
    FieldDeductible ->
      define "deductible" "Deductible" MoneyKind
        ["Property Deductible", "All Other Perils Deductible"]
    FieldLocationLimit ->
      define "location_limit" "Location limit / sublimit" MoneyKind
        ["Location Limit", "Sublimit", "Location Sublimit"]
    FieldPropertyDamage ->
      define "property_damage" "Property damage" MoneyKind
        ["Property Damage", "Property Damage Total"]
    FieldTimeElement ->
      define "time_element" "Time element" MoneyKind ["Time Element", "Time Element Total"]
    FieldTiv ->
      define "tiv" "TIV" MoneyKind ["Total Insured Value", "Total Insurable Value"]
    FieldFloodZone -> define "flood_zone" "Flood zone" TextKind ["Flood Zone"]
    FieldDistanceToCoast ->
      define "distance_to_coast" "Distance to coast (mi)" NumberKind
        ["Distance to Coast", "Distance to Coast (Miles)"]
    FieldEarthquakeZone ->
      define "earthquake_zone" "Earthquake zone" TextKind ["Earthquake Zone", "EQ Zone"]
    FieldWindHailZone ->
      define "wind_hail_zone" "Wind / hail zone" TextKind
        ["Wind Zone", "Wind/Hail Zone", "Wind Hail Zone"]
    FieldNotes -> define "notes" "Notes" TextKind ["Notes", "Comments", "Location Notes"]
  where
    define :: Text -> Text -> FieldKind -> [Text] -> FieldDefinition
    define key label kind aliases =
      FieldDefinition
        { fieldDefinitionKey = key
        , fieldDefinitionLabel = label
        , fieldDefinitionKind = kind
        , fieldDefinitionAliases = aliases
        }

-- | Which source column (by its exact heading) holds each field.
type ColumnMapping = Map SovField Text

-- | Make a heading comparable: lower case, every run of punctuation or
-- spaces becomes a single space. "Rents / BI" and "rents bi" are the same.
normaliseHeader :: Text -> Text
normaliseHeader heading =
  T.unwords (T.words (T.map toSpaceUnlessLetterOrDigit (T.toLower heading)))
  where
    toSpaceUnlessLetterOrDigit :: Char -> Char
    toSpaceUnlessLetterOrDigit character
      | isAsciiLower character = character
      | isDigit character = character
      | otherwise = ' '

-- | Each normalised name (the label first, then every alias) and the field
-- it belongs to. If two fields claim the same name, the first one wins.
aliasTable :: Map Text SovField
aliasTable = Map.fromListWith keepFirstClaim (labelEntries ++ aliasEntries)
  where
    labelEntries :: [(Text, SovField)]
    labelEntries = [(normaliseHeader (fieldLabel field), field) | field <- allSovFields]

    aliasEntries :: [(Text, SovField)]
    aliasEntries =
      [ (normaliseHeader alias, field)
      | field <- allSovFields
      , alias <- fieldDefinitionAliases (fieldDefinition field)
      ]

    keepFirstClaim :: SovField -> SovField -> SovField
    keepFirstClaim _newer older = older

-- | Which field a column heading refers to, if we recognise it.
fieldForHeader :: Text -> Maybe SovField
fieldForHeader heading = Map.lookup (normaliseHeader heading) aliasTable

-- | How many different fields a row of headings matches. The real header row
-- of a schedule is the row with the highest score.
headerScore :: [Text] -> Int
headerScore headings =
  Set.size (Set.fromList [field | Just field <- map fieldForHeader headings])

-- | Suggest which source column holds which field. Where two columns match
-- the same field, the left-most one wins. If only a "construction as
-- provided" column exists, it is also used for the construction type.
suggestMapping :: [Text] -> ColumnMapping
suggestMapping columns =
  let firstPerName = firstColumnForEachName columns
      mapped = foldl' claimField Map.empty firstPerName
   in addConstructionDefault mapped
  where
    claimField :: ColumnMapping -> Text -> ColumnMapping
    claimField mapping column =
      case fieldForHeader column of
        Just field | not (Map.member field mapping) -> Map.insert field column mapping
        _ -> mapping

    addConstructionDefault :: ColumnMapping -> ColumnMapping
    addConstructionDefault mapping =
      case (Map.lookup FieldConstructionAsProvided mapping, Map.lookup FieldConstructionType mapping) of
        (Just column, Nothing) -> Map.insert FieldConstructionType column mapping
        _ -> mapping

-- | Keep only the first column for each normalised heading, in column order.
firstColumnForEachName :: [Text] -> [Text]
firstColumnForEachName columns = reverse (snd (foldl' keepIfNew (Set.empty, []) columns))
  where
    keepIfNew :: (Set.Set Text, [Text]) -> Text -> (Set.Set Text, [Text])
    keepIfNew (seen, kept) column =
      let name = normaliseHeader column
       in if Set.member name seen
            then (seen, kept)
            else (Set.insert name seen, column : kept)
