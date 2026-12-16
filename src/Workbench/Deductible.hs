{-# LANGUAGE OverloadedStrings #-}

-- | Deductibles, flat and percentage, per peril.
--
-- Insurance view: each peril carries its own deductible, written either as
-- a flat amount ("$50,000 per occurrence") or as a percentage of values
-- ("5% of TIV at the affected location") with an optional minimum and
-- maximum in dollars.
--
-- The percentage rules follow how Nat Cat wordings read:
--
-- * __Per unit, per location.__ The percentage is worked out separately for
--   each affected unit (Building, BPP, Time Element) at each affected
--   location. Location 2 is never charged because Location 1 was damaged,
--   and a unit with no loss is never charged.
-- * __The base is chosen on the rule.__ Either each unit's own value (the
--   Building deductible is a percentage of the Building value, and so on),
--   or the combined TIV of the location (Building + BPP + BI/EE), in which
--   case one deductible applies to the whole location's loss.
-- * __Minimum and maximum.__ The amount is
--   @max minimum (min maximum raw)@, and the rule says whether that applies
--   to each unit or location on its own, or once to the whole occurrence
--   (the percentage amounts are added up, then limited).
-- * __A deductible cannot take more than the loss it is deducted from.__
--
-- A flat deductible is a single amount per occurrence.
--
-- Rounding: each percentage amount is rounded to the nearest cent, exact
-- halves away from zero ('roundToCents'), on the full base.
--
-- Haskell view: 'DeductibleRule', 'LocationExposure' and 'LocationLoss' can
-- only be built with their smart constructors, which return
-- @Either DeductibleError@.
module Workbench.Deductible
  ( -- * Rules
    PercentBase (..)
  , CapScope (..)
  , PercentageTerms
  , percentageTermsPercent
  , percentageTermsBase
  , percentageTermsMinimum
  , percentageTermsMaximum
  , percentageTermsCapScope
  , DeductibleForm (..)
  , DeductibleRule
  , deductiblePeril
  , deductibleForm
  , mkFlatRule
  , mkPercentageRule
  , ruleForPeril
  , checkOneRulePerPeril
  , applyCaps
    -- * Values and losses at locations
  , LocationExposure
  , exposureLocation
  , exposureBuilding
  , exposureBpp
  , exposureTimeElement
  , exposureTiv
  , mkLocationExposure
  , LocationLoss
  , lossLocation
  , lossBuilding
  , lossBpp
  , lossTimeElement
  , lossTotal
  , mkLocationLoss
    -- * The calculation
  , DeductibleUnit (..)
  , deductibleUnitLabel
  , DeductibleLine (..)
  , DeductibleOutcome (..)
  , calculateDeductible
    -- * Errors
  , DeductibleError (..)
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Workbench.Money
import Workbench.Peril

-- | What a percentage deductible is a percentage of.
data PercentBase
  = BaseIndividualUnitValue
  -- ^ Each unit's own value: Building alone, BPP alone, BI/EE alone.
  | BaseCombinedLocationTiv
  -- ^ The combined TIV of the location: Building + BPP + BI/EE.
  deriving (Eq, Show)

-- | Where a minimum and maximum apply.
data CapScope
  = CapPerUnitLocation
  -- ^ To each unit (or, on a combined-TIV base, each location) on its own.
  | CapPerOccurrence
  -- ^ Once, to the percentage amounts added up across the whole claim.
  deriving (Eq, Show)

-- | The terms of a percentage deductible. Built only with 'mkPercentageRule'.
data PercentageTerms = PercentageTerms
  { percentageTermsStoredPercent :: Percent
  , percentageTermsStoredBase :: PercentBase
  , percentageTermsStoredMinimum :: Maybe Money
  , percentageTermsStoredMaximum :: Maybe Money
  , percentageTermsStoredCapScope :: CapScope
  }
  deriving (Eq, Show)

-- | The percentage, in percent points (5 means 5%).
percentageTermsPercent :: PercentageTerms -> Percent
percentageTermsPercent = percentageTermsStoredPercent

-- | What the percentage is applied to.
percentageTermsBase :: PercentageTerms -> PercentBase
percentageTermsBase = percentageTermsStoredBase

-- | The floor in dollars, if the wording has one.
percentageTermsMinimum :: PercentageTerms -> Maybe Money
percentageTermsMinimum = percentageTermsStoredMinimum

-- | The ceiling in dollars, if the wording has one.
percentageTermsMaximum :: PercentageTerms -> Maybe Money
percentageTermsMaximum = percentageTermsStoredMaximum

-- | Whether the floor and ceiling apply per unit or per occurrence.
percentageTermsCapScope :: PercentageTerms -> CapScope
percentageTermsCapScope = percentageTermsStoredCapScope

-- | The two forms a deductible can take.
data DeductibleForm
  = FlatForm Money
  -- ^ A flat amount per occurrence.
  | PercentageForm PercentageTerms
  deriving (Eq, Show)

-- | The deductible for one peril. Built only with 'mkFlatRule' and
-- 'mkPercentageRule'.
data DeductibleRule = DeductibleRule
  { deductibleStoredPeril :: Peril
  , deductibleStoredForm :: DeductibleForm
  }
  deriving (Eq, Show)

-- | The peril the rule belongs to.
deductiblePeril :: DeductibleRule -> Peril
deductiblePeril = deductibleStoredPeril

-- | Flat or percentage, with its terms.
deductibleForm :: DeductibleRule -> DeductibleForm
deductibleForm = deductibleStoredForm

-- | A flat deductible, such as $50,000 per occurrence. Nil is allowed (a nil
-- deductible is a real thing); a negative amount is not.
mkFlatRule :: Peril -> Money -> Either DeductibleError DeductibleRule
mkFlatRule peril amount
  | amount < zeroMoney = Left (FlatDeductibleCannotBeNegative amount)
  | otherwise = Right (DeductibleRule peril (FlatForm (roundToCents amount)))

-- | A percentage deductible.
--
-- Rules: the percentage is above nil and no more than 100; the minimum and
-- maximum are not negative; the minimum is not above the maximum.
mkPercentageRule ::
  Peril ->
  Percent ->
  PercentBase ->
  Maybe Money ->
  Maybe Money ->
  CapScope ->
  Either DeductibleError DeductibleRule
mkPercentageRule peril percent base minimumAmount maximumAmount scope
  | percentPoints percent <= 0 || percentPoints percent > 100 = Left (PercentageMustBeAboveNilUpTo100 percent)
  | Just negativeFloor <- minimumAmount, negativeFloor < zeroMoney = Left (MinimumCannotBeNegative negativeFloor)
  | Just negativeCeiling <- maximumAmount, negativeCeiling < zeroMoney = Left (MaximumCannotBeNegative negativeCeiling)
  | otherwise =
      case (minimumAmount, maximumAmount) of
        (Just floorAmount, Just ceilingAmount)
          | floorAmount > ceilingAmount -> Left (MinimumAboveMaximum floorAmount ceilingAmount)
        _ ->
          Right
            ( DeductibleRule
                peril
                ( PercentageForm
                    PercentageTerms
                      { percentageTermsStoredPercent = percent
                      , percentageTermsStoredBase = base
                      , percentageTermsStoredMinimum = fmap roundToCents minimumAmount
                      , percentageTermsStoredMaximum = fmap roundToCents maximumAmount
                      , percentageTermsStoredCapScope = scope
                      }
                )
            )

-- | The rule for a peril, if the list has one.
ruleForPeril :: Peril -> [DeductibleRule] -> Maybe DeductibleRule
ruleForPeril peril rules =
  case [rule | rule <- rules, deductiblePeril rule == peril] of
    (found : _) -> Just found
    [] -> Nothing

-- | A policy has one deductible rule per peril. Refuse a list that has two.
checkOneRulePerPeril :: [DeductibleRule] -> Either DeductibleError [DeductibleRule]
checkOneRulePerPeril rules =
  let perils = map deductiblePeril rules
   in case [peril | (index, peril) <- zip [0 :: Int ..] perils, peril `elem` take index perils] of
        (repeated : _) -> Left (DuplicateRuleForPeril repeated)
        [] -> Right rules

-- | The minimum and maximum, applied as @max minimum (min maximum raw)@.
-- A missing minimum or maximum simply does not limit.
applyCaps :: Maybe Money -> Maybe Money -> Money -> Money
applyCaps minimumAmount maximumAmount raw =
  let belowCeiling = maybe raw (\ceilingAmount -> min ceilingAmount raw) maximumAmount
   in maybe belowCeiling (\floorAmount -> max floorAmount belowCeiling) minimumAmount

-- | The insured values at one location. TIV is never stored: it is always
-- worked out from the three parts ('exposureTiv'). Built only with
-- 'mkLocationExposure'.
data LocationExposure = LocationExposure
  { exposureStoredLocation :: Text
  , exposureStoredBuilding :: Money
  , exposureStoredBpp :: Money
  , exposureStoredTimeElement :: Money
  }
  deriving (Eq, Show)

-- | The location's name or number, as on the schedule.
exposureLocation :: LocationExposure -> Text
exposureLocation = exposureStoredLocation

-- | Building value.
exposureBuilding :: LocationExposure -> Money
exposureBuilding = exposureStoredBuilding

-- | Business Personal Property (contents) value.
exposureBpp :: LocationExposure -> Money
exposureBpp = exposureStoredBpp

-- | Business Income / Extra Expense (Time Element) value.
exposureTimeElement :: LocationExposure -> Money
exposureTimeElement = exposureStoredTimeElement

-- | TIV = Building + BPP + BI/EE.
exposureTiv :: LocationExposure -> Money
exposureTiv exposure =
  sumMoney [exposureBuilding exposure, exposureBpp exposure, exposureTimeElement exposure]

-- | Build the values of one location. A value of nil is fine (many
-- locations have no BI/EE); a negative value or a blank name is not.
mkLocationExposure :: Text -> Money -> Money -> Money -> Either DeductibleError LocationExposure
mkLocationExposure name building bpp timeElement
  | T.null (T.strip name) = Left LocationNameMissing
  | building < zeroMoney = Left (ValueCannotBeNegative name building)
  | bpp < zeroMoney = Left (ValueCannotBeNegative name bpp)
  | timeElement < zeroMoney = Left (ValueCannotBeNegative name timeElement)
  | otherwise = Right (LocationExposure (T.strip name) building bpp timeElement)

-- | The loss at one location, by unit. A unit with no loss is nil. Built
-- only with 'mkLocationLoss'.
data LocationLoss = LocationLoss
  { lossStoredLocation :: Text
  , lossStoredBuilding :: Money
  , lossStoredBpp :: Money
  , lossStoredTimeElement :: Money
  }
  deriving (Eq, Show)

-- | The location the loss is at.
lossLocation :: LocationLoss -> Text
lossLocation = lossStoredLocation

-- | Building loss.
lossBuilding :: LocationLoss -> Money
lossBuilding = lossStoredBuilding

-- | BPP (contents) loss.
lossBpp :: LocationLoss -> Money
lossBpp = lossStoredBpp

-- | Time Element (BI/EE) loss.
lossTimeElement :: LocationLoss -> Money
lossTimeElement = lossStoredTimeElement

-- | All three units at the location added up.
lossTotal :: LocationLoss -> Money
lossTotal loss = sumMoney [lossBuilding loss, lossBpp loss, lossTimeElement loss]

-- | Build the loss at one location.
mkLocationLoss :: Text -> Money -> Money -> Money -> Either DeductibleError LocationLoss
mkLocationLoss name building bpp timeElement
  | T.null (T.strip name) = Left LocationNameMissing
  | building < zeroMoney = Left (LossAmountCannotBeNegative name building)
  | bpp < zeroMoney = Left (LossAmountCannotBeNegative name bpp)
  | timeElement < zeroMoney = Left (LossAmountCannotBeNegative name timeElement)
  | otherwise = Right (LocationLoss (T.strip name) building bpp timeElement)

-- | What a deductible line is charged against.
data DeductibleUnit
  = DeductibleOnBuilding
  | DeductibleOnBpp
  | DeductibleOnTimeElement
  | DeductibleOnWholeLocation
  -- ^ A combined-TIV deductible, taken once off the whole location's loss.
  deriving (Eq, Show)

-- | The name used on a claim sheet.
deductibleUnitLabel :: DeductibleUnit -> Text
deductibleUnitLabel unit =
  case unit of
    DeductibleOnBuilding -> "Building"
    DeductibleOnBpp -> "BPP"
    DeductibleOnTimeElement -> "Time Element (BI/EE)"
    DeductibleOnWholeLocation -> "Whole location"

-- | One line of the deductible working: one affected unit at one affected
-- location (or one affected location, on a combined-TIV base).
data DeductibleLine = DeductibleLine
  { deductibleLineLocation :: Text
  , deductibleLineUnit :: DeductibleUnit
  , deductibleLineLoss :: Money
  , deductibleLineBase :: Money
  -- ^ The value the percentage was taken of.
  , deductibleLinePercentAmount :: Money
  -- ^ The percentage of the base, rounded to the cent, before any minimum or maximum.
  , deductibleLineAfterCaps :: Money
  -- ^ After the minimum and maximum when they apply per unit or location; the same as the percentage amount when they apply per occurrence.
  , deductibleLineApplied :: Maybe Money
  -- ^ What was taken off this line's loss (never more than the loss). 'Nothing' when the caps apply per occurrence, because the deductible is then taken once off the whole claim.
  }
  deriving (Eq, Show)

-- | The result for a whole claim under one peril.
data DeductibleOutcome = DeductibleOutcome
  { outcomeLines :: [DeductibleLine]
  -- ^ Empty for a flat deductible and for a claim with no loss.
  , outcomeTotalLoss :: Money
  , outcomeDeductibleCalculated :: Money
  -- ^ What the wording says the deductible is, before it is limited to the loss.
  , outcomeDeductibleApplied :: Money
  -- ^ What is actually taken off: never more than the loss.
  , outcomePayableAfterDeductible :: Money
  -- ^ Loss less deductible. This is the figure the sublimits and the tower see.
  }
  deriving (Eq, Show)

-- | Work out the deductible for one peril's claim.
--
-- The exposures are the schedule's locations; the losses are the damaged
-- locations. Only locations and units with a loss above nil are charged.
calculateDeductible :: DeductibleRule -> [LocationExposure] -> [LocationLoss] -> Either DeductibleError DeductibleOutcome
calculateDeductible rule exposures losses = do
  checkNoRepeats DuplicateExposureLocation (map exposureLocation exposures)
  checkNoRepeats DuplicateLossLocation (map lossLocation losses)
  paired <- traverse (pairWithExposure exposures) losses
  let affected = [pair | pair@(loss, _) <- paired, lossTotal loss > zeroMoney]
  let totalLoss = sumMoney [lossTotal loss | (loss, _) <- affected]
  case deductibleForm rule of
    FlatForm amount ->
      Right (finishFlat amount totalLoss)
    PercentageForm terms ->
      Right (finishPercentage terms affected totalLoss)

-- | Refuse a list with a repeated name.
checkNoRepeats :: (Text -> DeductibleError) -> [Text] -> Either DeductibleError ()
checkNoRepeats makeError names =
  case [name | (index, name) <- zip [0 :: Int ..] names, name `elem` take index names] of
    (repeated : _) -> Left (makeError repeated)
    [] -> Right ()

-- | Find the schedule values for a damaged location.
pairWithExposure :: [LocationExposure] -> LocationLoss -> Either DeductibleError (LocationLoss, LocationExposure)
pairWithExposure exposures loss =
  case [exposure | exposure <- exposures, exposureLocation exposure == lossLocation loss] of
    (found : _) -> Right (loss, found)
    [] -> Left (LossAtUnknownLocation (lossLocation loss))

-- | A flat deductible: once, off the whole occurrence.
finishFlat :: Money -> Money -> DeductibleOutcome
finishFlat amount totalLoss =
  let applied = min amount totalLoss
   in DeductibleOutcome [] totalLoss amount applied (subtractMoney totalLoss applied)

-- | A percentage deductible.
finishPercentage :: PercentageTerms -> [(LocationLoss, LocationExposure)] -> Money -> DeductibleOutcome
finishPercentage terms affected totalLoss =
  let percent = percentageTermsPercent terms
      floorAmount = percentageTermsMinimum terms
      ceilingAmount = percentageTermsMaximum terms
      rawLines = concatMap (rawLinesFor (percentageTermsBase terms) percent) affected
   in case percentageTermsCapScope terms of
        CapPerUnitLocation ->
          let capped = [capLine floorAmount ceilingAmount line | line <- rawLines]
              calculated = sumMoney (map deductibleLineAfterCaps capped)
              applied = sumMoney [amount | Just amount <- map deductibleLineApplied capped]
           in DeductibleOutcome capped totalLoss calculated applied (subtractMoney totalLoss applied)
        CapPerOccurrence ->
          let rawTotal = sumMoney (map deductibleLinePercentAmount rawLines)
              calculated = if null rawLines then zeroMoney else applyCaps floorAmount ceilingAmount rawTotal
              applied = min calculated totalLoss
           in DeductibleOutcome rawLines totalLoss calculated applied (subtractMoney totalLoss applied)

-- | The lines before any minimum or maximum, for one damaged location.
rawLinesFor :: PercentBase -> Percent -> (LocationLoss, LocationExposure) -> [DeductibleLine]
rawLinesFor base percent (loss, exposure) =
  case base of
    BaseCombinedLocationTiv ->
      [makeLine (lossLocation loss) DeductibleOnWholeLocation (lossTotal loss) (exposureTiv exposure)]
    BaseIndividualUnitValue ->
      [ makeLine (lossLocation loss) unit unitLoss unitValue
      | (unit, unitLoss, unitValue) <-
          [ (DeductibleOnBuilding, lossBuilding loss, exposureBuilding exposure)
          , (DeductibleOnBpp, lossBpp loss, exposureBpp exposure)
          , (DeductibleOnTimeElement, lossTimeElement loss, exposureTimeElement exposure)
          ]
      , unitLoss > zeroMoney
      ]
  where
    makeLine :: Text -> DeductibleUnit -> Money -> Money -> DeductibleLine
    makeLine location unit unitLoss unitBase =
      let amount = roundToCents (moneyTimesPercent unitBase percent)
       in DeductibleLine location unit unitLoss unitBase amount amount Nothing

-- | Apply the minimum and maximum to one line, and limit it to its loss.
capLine :: Maybe Money -> Maybe Money -> DeductibleLine -> DeductibleLine
capLine floorAmount ceilingAmount line =
  let capped = applyCaps floorAmount ceilingAmount (deductibleLinePercentAmount line)
   in line
        { deductibleLineAfterCaps = capped
        , deductibleLineApplied = Just (min capped (deductibleLineLoss line))
        }

-- | Why a rule, a value, a loss or a claim was refused.
data DeductibleError
  = FlatDeductibleCannotBeNegative Money
  | PercentageMustBeAboveNilUpTo100 Percent
  | MinimumCannotBeNegative Money
  | MaximumCannotBeNegative Money
  | MinimumAboveMaximum Money Money
  | LocationNameMissing
  | ValueCannotBeNegative Text Money
  | LossAmountCannotBeNegative Text Money
  | DuplicateExposureLocation Text
  | DuplicateLossLocation Text
  | LossAtUnknownLocation Text
  | DuplicateRuleForPeril Peril
  deriving (Eq, Show)
