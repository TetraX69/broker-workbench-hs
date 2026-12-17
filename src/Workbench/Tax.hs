{-# LANGUAGE OverloadedStrings #-}

-- | Surplus lines taxes and stamping fees.
--
-- Insurance view: when a risk is placed with a non-admitted (surplus lines)
-- carrier, the state charges surplus lines tax and, usually, a stamping fee
-- to the stamping office. They are separate line items on the invoice. They
-- are never folded into the premium, and they are worked out on the premium
-- (and, in some states, the taxable fees) before the broker's commission.
--
-- Two rules are fixed here:
--
-- * __Home state (NRRA).__ The whole tax and fee goes to one state, the
--   __state of filing__. It is the insured's home state unless the placement
--   names a different one ('placementTaxFilingStateOverride'). The tax is
--   never split between states by where the locations are.
-- * __Each line says what it taxes.__ Every tax or fee line of a state is
--   either 'PremiumOnly' or 'PremiumPlusFees' (premium plus taxable broker
--   and policy fees). It is a field on the line, not buried in the
--   arithmetic, because lines of one state can differ: Illinois charges its
--   Fire Marshal tax on premium only, and its other lines on premium plus
--   fees.
--
-- Rounding: each tax or fee line is its rate times the full taxable base,
-- rounded to the nearest cent, exact halves away from zero
-- ('roundToCents'), the same rule as premium. The total is the sum of the
-- rounded lines. A negative premium (a return premium on an endorsement)
-- gives negative taxes of the same size.
--
-- Haskell view: the states live in a 'TaxTable', which is plain data. To add
-- a state, or change a rate, build the lines with 'mkTaxComponent', put them
-- in a 'StateTaxRule' with 'mkStateTaxRule'
-- and call 'setStateRule'. Nothing in 'calculateTaxes' names a state.
--
-- __Effective dates.__ A state changes its rates from time to time, so a
-- state's schedule is kept as dated versions. Each version says the day it
-- starts ('stateRuleEffectiveFrom') and, optionally, the last day it applies
-- ('stateRuleEffectiveTo'). A placement is taxed on the schedule in force on
-- its __applicable date__, normally the policy inception date, which also
-- governs mid-term endorsements. A policy incepting the day before a rate
-- change keeps the old rate for its whole term; one incepting on the change
-- day gets the new rate. A date before a state's earliest version is refused
-- rather than quietly given a later rate.
--
-- The seed rates in 'defaultTaxTable' are the figures supplied by the
-- broker, dated from 1 January 2024 as a starting point. Check them against
-- each state, and add dated versions as states change, before relying on them
-- for a live placement.
module Workbench.Tax
  ( -- * States
    StateCode
  , stateCodeText
  , mkStateCode
    -- * Rules
  , TaxableBasis (..)
  , taxableBasisLabel
  , TaxComponentKind (..)
  , TaxComponent
  , taxComponentName
  , taxComponentKind
  , taxComponentBasis
  , taxComponentRate
  , mkTaxComponent
  , StateTaxRule
  , stateRuleState
  , stateRuleEffectiveFrom
  , stateRuleEffectiveTo
  , stateRuleComponents
  , mkStateTaxRule
    -- * The table
  , TaxTable
  , mkTaxTable
  , defaultTaxTable
  , taxTableRules
  , taxTableStates
  , taxTableVersions
  , lookupStateRule
  , setStateRule
  , removeStateRule
    -- * Filing
  , PlacementTaxState (..)
  , stateOfFiling
    -- * The calculation
  , TaxLineItem (..)
  , TaxStatement (..)
  , calculateTaxes
    -- * Errors
  , TaxError (..)
  ) where

import Data.Char (isAsciiUpper)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, fromGregorian)
import Workbench.Money

-- | A two-letter US state code such as @FL@. Built only with 'mkStateCode'.
newtype StateCode = StateCode Text
  deriving (Eq, Ord, Show)

-- | The two letters.
stateCodeText :: StateCode -> Text
stateCodeText (StateCode code) = code

-- | Read a state code. Case and spaces are forgiven (@" fl "@ is @FL@);
-- anything that is not two letters is refused.
mkStateCode :: Text -> Either TaxError StateCode
mkStateCode input =
  let code = T.toUpper (T.strip input)
   in if T.length code == 2 && T.all isAsciiUpper code
        then Right (StateCode code)
        else Left (StateCodeInvalid input)

-- | What a state applies its tax to.
data TaxableBasis
  = PremiumOnly
  -- ^ The gross placed premium.
  | PremiumPlusFees
  -- ^ The gross placed premium plus taxable broker and policy fees.
  deriving (Eq, Show)

-- | The wording used on a tax schedule.
taxableBasisLabel :: TaxableBasis -> Text
taxableBasisLabel basis =
  case basis of
    PremiumOnly -> "gross placed premium"
    PremiumPlusFees -> "gross placed premium plus taxable fees"

-- | What kind of charge a line is.
data TaxComponentKind
  = KindSurplusLinesTax
  | KindStampingFee
  | KindFireMarshalTax
  | KindOtherLevy
  deriving (Eq, Show)

-- | One rate in a state's schedule, for example "FSLSO stamping fee 0.06%".
-- Built only with 'mkTaxComponent'.
data TaxComponent = TaxComponent
  { taxComponentStoredName :: Text
  , taxComponentStoredKind :: TaxComponentKind
  , taxComponentStoredBasis :: TaxableBasis
  , taxComponentStoredRate :: Percent
  }
  deriving (Eq, Show)

-- | The name shown on the invoice.
taxComponentName :: TaxComponent -> Text
taxComponentName = taxComponentStoredName

-- | Tax, stamping fee, fire marshal tax or other levy.
taxComponentKind :: TaxComponent -> TaxComponentKind
taxComponentKind = taxComponentStoredKind

-- | What this line is charged on: premium only, or premium plus fees.
taxComponentBasis :: TaxComponent -> TaxableBasis
taxComponentBasis = taxComponentStoredBasis

-- | The rate, in percent points (4.94 means 4.94%).
taxComponentRate :: TaxComponent -> Percent
taxComponentRate = taxComponentStoredRate

-- | Build one line. It needs a name, what it is charged on, and a rate from
-- 0 to 100.
mkTaxComponent :: Text -> TaxComponentKind -> TaxableBasis -> Percent -> Either TaxError TaxComponent
mkTaxComponent name kind basis rate
  | T.null (T.strip name) = Left TaxComponentNameMissing
  | percentPoints rate < 0 || percentPoints rate > 100 = Left (TaxRateOutOfRange name rate)
  | otherwise = Right (TaxComponent (T.strip name) kind basis rate)

-- | Everything one state charges during one period of time. Built only with
-- 'mkStateTaxRule'. A state has one of these for each rate change it has had.
data StateTaxRule = StateTaxRule
  { stateRuleStoredState :: StateCode
  , stateRuleStoredEffectiveFrom :: Day
  , stateRuleStoredEffectiveTo :: Maybe Day
  , stateRuleStoredComponents :: [TaxComponent]
  }
  deriving (Eq, Show)

-- | The state.
stateRuleState :: StateTaxRule -> StateCode
stateRuleState = stateRuleStoredState

-- | The first day this schedule applies.
stateRuleEffectiveFrom :: StateTaxRule -> Day
stateRuleEffectiveFrom = stateRuleStoredEffectiveFrom

-- | The last day this schedule applies (that day included), if it is known.
-- Without one, the schedule applies until a later version takes over.
stateRuleEffectiveTo :: StateTaxRule -> Maybe Day
stateRuleEffectiveTo = stateRuleStoredEffectiveTo

-- | The state's tax and fee lines, in invoice order.
stateRuleComponents :: StateTaxRule -> [TaxComponent]
stateRuleComponents = stateRuleStoredComponents

-- | Build one dated version of a state's rule. It needs the day it starts,
-- optionally the last day it applies (one-day schedules are allowed, but not
-- one that ends before it starts), at least one line, and no two lines may
-- share a name.
mkStateTaxRule :: StateCode -> Day -> Maybe Day -> [TaxComponent] -> Either TaxError StateTaxRule
mkStateTaxRule state effectiveFrom effectiveTo components
  | null components = Left (NoTaxComponents state)
  | Just lastDay <- effectiveTo, lastDay < effectiveFrom = Left (ScheduleEndsBeforeItStarts state effectiveFrom lastDay)
  | otherwise =
      let names = map taxComponentName components
       in case [name | (index, name) <- zip [0 :: Int ..] names, name `elem` take index names] of
            (repeated : _) -> Left (DuplicateTaxComponent state repeated)
            [] -> Right (StateTaxRule state effectiveFrom effectiveTo components)

-- | The states the workbench knows how to tax, with every dated version of
-- each. Plain data, so a state can be added or changed without touching the
-- arithmetic.
newtype TaxTable = TaxTable [StateTaxRule]
  deriving (Eq, Show)

-- | The state and start day that identify one version.
versionKey :: StateTaxRule -> (StateCode, Day)
versionKey rule = (stateRuleState rule, stateRuleEffectiveFrom rule)

-- | Build a table. A state may have many versions, but only one starting on
-- any given day.
mkTaxTable :: [StateTaxRule] -> Either TaxError TaxTable
mkTaxTable rules =
  let keys = map versionKey rules
   in case [key | (index, key) <- zip [0 :: Int ..] keys, key `elem` take index keys] of
        ((state, day) : _) -> Left (DuplicateStateRule state day)
        [] -> Right (TaxTable rules)

-- | Every version in the table.
taxTableRules :: TaxTable -> [StateTaxRule]
taxTableRules (TaxTable rules) = rules

-- | The states in the table, each once, in the order they first appear.
taxTableStates :: TaxTable -> [StateCode]
taxTableStates table = keepFirsts (map stateRuleState (taxTableRules table))
  where
    keepFirsts :: [StateCode] -> [StateCode]
    keepFirsts states = [state | (index, state) <- zip [0 :: Int ..] states, state `notElem` take index states]

-- | The versions of one state, newest start day first.
taxTableVersions :: TaxTable -> StateCode -> [StateTaxRule]
taxTableVersions table state =
  sortOn (Down . stateRuleEffectiveFrom) [rule | rule <- taxTableRules table, stateRuleState rule == state]

-- | The schedule in force for a state on a day: the version that started
-- most recently on or before that day. It is refused if the state is not in
-- the table, if the day is before the state's first version, or if that
-- version has an end day that has already passed.
lookupStateRule :: TaxTable -> StateCode -> Day -> Either TaxError StateTaxRule
lookupStateRule table state day =
  case taxTableVersions table state of
    [] -> Left (StateNotInTable state)
    versions ->
      case [rule | rule <- versions, stateRuleEffectiveFrom rule <= day] of
        [] -> Left (NoScheduleInForce state day)
        (latest : _) ->
          case stateRuleEffectiveTo latest of
            Just lastDay | day > lastDay -> Left (NoScheduleInForce state day)
            _ -> Right latest

-- | Add a version, or replace the version of the same state that starts on
-- the same day.
setStateRule :: StateTaxRule -> TaxTable -> TaxTable
setStateRule rule (TaxTable rules) =
  let key = versionKey rule
   in if any (\existing -> versionKey existing == key) rules
        then TaxTable [if versionKey existing == key then rule else existing | existing <- rules]
        else TaxTable (rules ++ [rule])

-- | Take a state, with all of its versions, out of the table.
removeStateRule :: StateCode -> TaxTable -> TaxTable
removeStateRule state (TaxTable rules) =
  TaxTable [rule | rule <- rules, stateRuleState rule /= state]

-- | The day the seed schedules start. A starting point, not a statement of
-- when any state set its rates.
seedEffectiveFrom :: Day
seedEffectiveFrom = fromGregorian 2024 1 1

-- | The starting table: FL, TX, CA, NY and IL, as supplied by the broker, each
-- one version starting on 'seedEffectiveFrom'. Every line taxes the gross
-- placed premium plus taxable fees, except the Illinois Fire Marshal tax,
-- which is charged on premium only.
defaultTaxTable :: TaxTable
defaultTaxTable =
  TaxTable
    [ seed "FL" [("Florida surplus lines tax", KindSurplusLinesTax, PremiumPlusFees, Percent 4.94), ("FSLSO stamping fee", KindStampingFee, PremiumPlusFees, Percent 0.06)]
    , seed "TX" [("Texas surplus lines tax", KindSurplusLinesTax, PremiumPlusFees, Percent 4.85), ("SLTX stamping fee", KindStampingFee, PremiumPlusFees, Percent 0.04)]
    , seed "CA" [("California surplus lines tax", KindSurplusLinesTax, PremiumPlusFees, Percent 3.00), ("SLA stamping fee", KindStampingFee, PremiumPlusFees, Percent 0.18)]
    , seed "NY" [("New York surplus lines tax", KindSurplusLinesTax, PremiumPlusFees, Percent 3.60), ("ELANY stamping fee", KindStampingFee, PremiumPlusFees, Percent 0.15)]
    , seed
        "IL"
        [ ("Illinois surplus lines tax", KindSurplusLinesTax, PremiumPlusFees, Percent 3.50)
        , ("Illinois stamping fee", KindStampingFee, PremiumPlusFees, Percent 0.04)
        , ("Illinois Fire Marshal tax", KindFireMarshalTax, PremiumOnly, Percent 1.00)
        ]
    ]
  where
    seed :: Text -> [(Text, TaxComponentKind, TaxableBasis, Percent)] -> StateTaxRule
    seed code components =
      StateTaxRule
        (StateCode code)
        seedEffectiveFrom
        Nothing
        [TaxComponent name kind basis rate | (name, kind, basis, rate) <- components]

-- | The state facts of one placement that decide where tax is filed.
data PlacementTaxState = PlacementTaxState
  { placementTaxHomeState :: StateCode
  -- ^ The insured's home state.
  , placementTaxFilingStateOverride :: Maybe StateCode
  -- ^ Only set when the placement is to be filed in a different state.
  }
  deriving (Eq, Show)

-- | The state that gets all of the tax and stamping fee: the override if
-- there is one, otherwise the insured's home state.
stateOfFiling :: PlacementTaxState -> StateCode
stateOfFiling placement =
  case placementTaxFilingStateOverride placement of
    Just overrideState -> overrideState
    Nothing -> placementTaxHomeState placement

-- | One tax or fee line on the invoice.
data TaxLineItem = TaxLineItem
  { taxLineName :: Text
  , taxLineKind :: TaxComponentKind
  , taxLineBasis :: TaxableBasis
  , taxLineBase :: Money
  -- ^ The amount this line's rate was applied to.
  , taxLineRate :: Percent
  , taxLineAmount :: Money
  }
  deriving (Eq, Show)

-- | The taxes and fees of a placement, filed in one state.
data TaxStatement = TaxStatement
  { taxStatementState :: StateCode
  , taxStatementApplicableDate :: Day
  -- ^ The day the schedule was chosen for: normally the policy inception.
  , taxStatementScheduleEffectiveFrom :: Day
  -- ^ The start day of the schedule version that was applied.
  , taxStatementGrossPremium :: Money
  -- ^ The gross placed premium the taxes were worked on.
  , taxStatementTaxableFees :: Money
  -- ^ The taxable fees, counted only by lines whose basis is 'PremiumPlusFees'.
  , taxStatementLines :: [TaxLineItem]
  , taxStatementTotal :: Money
  -- ^ The rounded lines added up. Separate from the premium.
  }
  deriving (Eq, Show)

-- | Work out the surplus lines tax and stamping fees.
--
-- The premium is the gross placed premium, before taxes, fees and
-- commission. The fees are the taxable broker and policy fees; each line
-- counts them only if its own basis is 'PremiumPlusFees'. The day picks the
-- schedule version: use the policy inception date.
calculateTaxes :: TaxTable -> PlacementTaxState -> Day -> Money -> Money -> Either TaxError TaxStatement
calculateTaxes table placement applicableDate grossPlacedPremium taxableFees
  | taxableFees < zeroMoney = Left (TaxableFeesCannotBeNegative taxableFees)
  | otherwise = do
      let filingState = stateOfFiling placement
      rule <- lookupStateRule table filingState applicableDate
      let items = map lineFor (stateRuleComponents rule)
      Right
        TaxStatement
          { taxStatementState = filingState
          , taxStatementApplicableDate = applicableDate
          , taxStatementScheduleEffectiveFrom = stateRuleEffectiveFrom rule
          , taxStatementGrossPremium = grossPlacedPremium
          , taxStatementTaxableFees = taxableFees
          , taxStatementLines = items
          , taxStatementTotal = sumMoney (map taxLineAmount items)
          }
  where
    baseFor :: TaxComponent -> Money
    baseFor component =
      case taxComponentBasis component of
        PremiumOnly -> grossPlacedPremium
        PremiumPlusFees -> addMoney grossPlacedPremium taxableFees

    lineFor :: TaxComponent -> TaxLineItem
    lineFor component =
      TaxLineItem
        (taxComponentName component)
        (taxComponentKind component)
        (taxComponentBasis component)
        (baseFor component)
        (taxComponentRate component)
        (roundToCents (moneyTimesPercent (baseFor component) (taxComponentRate component)))

-- | Why a state code, a rule, a table or a calculation was refused.
data TaxError
  = StateCodeInvalid Text
  | StateNotInTable StateCode
  | TaxRateOutOfRange Text Percent
  | TaxComponentNameMissing
  | NoTaxComponents StateCode
  | DuplicateTaxComponent StateCode Text
  | DuplicateStateRule StateCode Day
  -- ^ Two versions of a state's schedule start on the same day.
  | ScheduleEndsBeforeItStarts StateCode Day Day
  -- ^ The state, the start day and the (earlier) end day.
  | NoScheduleInForce StateCode Day
  -- ^ The state has schedules, but none covers this day.
  | TaxableFeesCannotBeNegative Money
  deriving (Eq, Show)
