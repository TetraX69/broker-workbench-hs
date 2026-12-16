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
-- * __Each state says what it taxes.__ A state's rule is either
--   'PremiumOnly' or 'PremiumPlusFees' (premium plus taxable broker and
--   policy fees). It is a field on the state's record, not buried in the
--   arithmetic.
--
-- Rounding: each tax or fee line is its rate times the full taxable base,
-- rounded to the nearest cent, exact halves away from zero
-- ('roundToCents'), the same rule as premium. The total is the sum of the
-- rounded lines. A negative premium (a return premium on an endorsement)
-- gives negative taxes of the same size.
--
-- Haskell view: the states live in a 'TaxTable', which is plain data. To add
-- a state, or change a rate, build a 'StateTaxRule' with 'mkStateTaxRule'
-- and call 'setStateRule'. Nothing in 'calculateTaxes' names a state.
--
-- The seed rates in 'defaultTaxTable' are the figures supplied by the
-- broker. They carry no effective dates, so check them against each state
-- before relying on them for a live placement.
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
  , taxComponentRate
  , mkTaxComponent
  , StateTaxRule
  , stateRuleState
  , stateRuleBasis
  , stateRuleComponents
  , mkStateTaxRule
    -- * The table
  , TaxTable
  , mkTaxTable
  , defaultTaxTable
  , taxTableRules
  , taxTableStates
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
import Data.Text (Text)
import qualified Data.Text as T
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
  , taxComponentStoredRate :: Percent
  }
  deriving (Eq, Show)

-- | The name shown on the invoice.
taxComponentName :: TaxComponent -> Text
taxComponentName = taxComponentStoredName

-- | Tax, stamping fee, fire marshal tax or other levy.
taxComponentKind :: TaxComponent -> TaxComponentKind
taxComponentKind = taxComponentStoredKind

-- | The rate, in percent points (4.94 means 4.94%).
taxComponentRate :: TaxComponent -> Percent
taxComponentRate = taxComponentStoredRate

-- | Build one rate. It needs a name and a rate from 0 to 100.
mkTaxComponent :: Text -> TaxComponentKind -> Percent -> Either TaxError TaxComponent
mkTaxComponent name kind rate
  | T.null (T.strip name) = Left TaxComponentNameMissing
  | percentPoints rate < 0 || percentPoints rate > 100 = Left (TaxRateOutOfRange name rate)
  | otherwise = Right (TaxComponent (T.strip name) kind rate)

-- | Everything one state charges. Built only with 'mkStateTaxRule'.
data StateTaxRule = StateTaxRule
  { stateRuleStoredState :: StateCode
  , stateRuleStoredBasis :: TaxableBasis
  , stateRuleStoredComponents :: [TaxComponent]
  }
  deriving (Eq, Show)

-- | The state.
stateRuleState :: StateTaxRule -> StateCode
stateRuleState = stateRuleStoredState

-- | What the state taxes: premium only, or premium plus fees.
stateRuleBasis :: StateTaxRule -> TaxableBasis
stateRuleBasis = stateRuleStoredBasis

-- | The state's tax and fee lines, in invoice order.
stateRuleComponents :: StateTaxRule -> [TaxComponent]
stateRuleComponents = stateRuleStoredComponents

-- | Build a state's rule. It needs at least one line, and no two lines may
-- share a name.
mkStateTaxRule :: StateCode -> TaxableBasis -> [TaxComponent] -> Either TaxError StateTaxRule
mkStateTaxRule state basis components
  | null components = Left (NoTaxComponents state)
  | otherwise =
      let names = map taxComponentName components
       in case [name | (index, name) <- zip [0 :: Int ..] names, name `elem` take index names] of
            (repeated : _) -> Left (DuplicateTaxComponent state repeated)
            [] -> Right (StateTaxRule state basis components)

-- | The states the workbench knows how to tax. Plain data, so a state can be
-- added or changed without touching the arithmetic.
newtype TaxTable = TaxTable [StateTaxRule]
  deriving (Eq, Show)

-- | Build a table. A state may appear only once.
mkTaxTable :: [StateTaxRule] -> Either TaxError TaxTable
mkTaxTable rules =
  let states = map stateRuleState rules
   in case [state | (index, state) <- zip [0 :: Int ..] states, state `elem` take index states] of
        (repeated : _) -> Left (DuplicateStateRule repeated)
        [] -> Right (TaxTable rules)

-- | The rules in the table.
taxTableRules :: TaxTable -> [StateTaxRule]
taxTableRules (TaxTable rules) = rules

-- | The states in the table.
taxTableStates :: TaxTable -> [StateCode]
taxTableStates table = map stateRuleState (taxTableRules table)

-- | The rule for a state.
lookupStateRule :: TaxTable -> StateCode -> Either TaxError StateTaxRule
lookupStateRule table state =
  case [rule | rule <- taxTableRules table, stateRuleState rule == state] of
    (found : _) -> Right found
    [] -> Left (StateNotInTable state)

-- | Add a state, or replace its rule if the table already has it.
setStateRule :: StateTaxRule -> TaxTable -> TaxTable
setStateRule rule (TaxTable rules) =
  let state = stateRuleState rule
   in if any (\existing -> stateRuleState existing == state) rules
        then TaxTable [if stateRuleState existing == state then rule else existing | existing <- rules]
        else TaxTable (rules ++ [rule])

-- | Take a state out of the table.
removeStateRule :: StateCode -> TaxTable -> TaxTable
removeStateRule state (TaxTable rules) =
  TaxTable [rule | rule <- rules, stateRuleState rule /= state]

-- | The starting table: FL, TX, CA, NY and IL, as supplied by the broker.
-- All five tax the gross placed premium plus taxable fees. Illinois also
-- charges a Fire Marshal tax on property premium, treated here as a line on
-- the same base.
defaultTaxTable :: TaxTable
defaultTaxTable =
  TaxTable
    [ seed "FL" [("Florida surplus lines tax", KindSurplusLinesTax, Percent 4.94), ("FSLSO stamping fee", KindStampingFee, Percent 0.06)]
    , seed "TX" [("Texas surplus lines tax", KindSurplusLinesTax, Percent 4.85), ("SLTX stamping fee", KindStampingFee, Percent 0.04)]
    , seed "CA" [("California surplus lines tax", KindSurplusLinesTax, Percent 3.00), ("SLA stamping fee", KindStampingFee, Percent 0.18)]
    , seed "NY" [("New York surplus lines tax", KindSurplusLinesTax, Percent 3.60), ("ELANY stamping fee", KindStampingFee, Percent 0.15)]
    , seed
        "IL"
        [ ("Illinois surplus lines tax", KindSurplusLinesTax, Percent 3.50)
        , ("Illinois stamping fee", KindStampingFee, Percent 0.04)
        , ("Illinois Fire Marshal tax", KindFireMarshalTax, Percent 1.00)
        ]
    ]
  where
    seed :: Text -> [(Text, TaxComponentKind, Percent)] -> StateTaxRule
    seed code components =
      StateTaxRule
        (StateCode code)
        PremiumPlusFees
        [TaxComponent name kind rate | (name, kind, rate) <- components]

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
  , taxLineRate :: Percent
  , taxLineAmount :: Money
  }
  deriving (Eq, Show)

-- | The taxes and fees of a placement, filed in one state.
data TaxStatement = TaxStatement
  { taxStatementState :: StateCode
  , taxStatementBasis :: TaxableBasis
  , taxStatementBase :: Money
  -- ^ The amount every rate was applied to.
  , taxStatementLines :: [TaxLineItem]
  , taxStatementTotal :: Money
  -- ^ The rounded lines added up. Separate from the premium.
  }
  deriving (Eq, Show)

-- | Work out the surplus lines tax and stamping fees.
--
-- The premium is the gross placed premium, before taxes, fees and
-- commission. The fees are the taxable broker and policy fees; they are
-- counted only in a state whose rule is 'PremiumPlusFees'.
calculateTaxes :: TaxTable -> PlacementTaxState -> Money -> Money -> Either TaxError TaxStatement
calculateTaxes table placement grossPlacedPremium taxableFees
  | taxableFees < zeroMoney = Left (TaxableFeesCannotBeNegative taxableFees)
  | otherwise = do
      let filingState = stateOfFiling placement
      rule <- lookupStateRule table filingState
      let base =
            case stateRuleBasis rule of
              PremiumOnly -> grossPlacedPremium
              PremiumPlusFees -> addMoney grossPlacedPremium taxableFees
          items = [lineFor base component | component <- stateRuleComponents rule]
      Right
        TaxStatement
          { taxStatementState = filingState
          , taxStatementBasis = stateRuleBasis rule
          , taxStatementBase = base
          , taxStatementLines = items
          , taxStatementTotal = sumMoney (map taxLineAmount items)
          }
  where
    lineFor :: Money -> TaxComponent -> TaxLineItem
    lineFor base component =
      TaxLineItem
        (taxComponentName component)
        (taxComponentKind component)
        (taxComponentRate component)
        (roundToCents (moneyTimesPercent base (taxComponentRate component)))

-- | Why a state code, a rule, a table or a calculation was refused.
data TaxError
  = StateCodeInvalid Text
  | StateNotInTable StateCode
  | TaxRateOutOfRange Text Percent
  | TaxComponentNameMissing
  | NoTaxComponents StateCode
  | DuplicateTaxComponent StateCode Text
  | DuplicateStateRule StateCode
  | TaxableFeesCannotBeNegative Money
  deriving (Eq, Show)
