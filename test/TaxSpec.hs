{-# LANGUAGE OverloadedStrings #-}

-- | Tests for surplus lines tax and stamping fees. Every figure is worked by hand.
module TaxSpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Money
import Workbench.Tax

state :: Text -> StateCode
state code = unwrap (mkStateCode code)

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

-- | A day well after the seed schedules start.
testDay :: Day
testDay = fromGregorian 2026 1 15

-- | The day the seed schedules start.
seedDay :: Day
seedDay = fromGregorian 2024 1 1

-- | A rule starting on the seed day with no end day.
mkRule :: StateCode -> [TaxComponent] -> Either TaxError StateTaxRule
mkRule code components = mkStateTaxRule code seedDay Nothing components

-- | The calculation, as at 'testDay'.
calculate :: TaxTable -> PlacementTaxState -> Money -> Money -> Either TaxError TaxStatement
calculate table placement = calculateTaxes table placement testDay

-- | A placement whose insured is based in the given state, filed there.
homeIn :: StateCode -> PlacementTaxState
homeIn home = PlacementTaxState home Nothing

-- | The tax and fee lines as (name, amount).
amounts :: TaxStatement -> [Money]
amounts = map taxLineAmount . taxStatementLines

taxesFor :: Text -> Integer -> Integer -> TaxStatement
taxesFor code premium fees =
  unwrap (calculate defaultTaxTable (homeIn (state code)) (usd premium) (usd fees))

-- | A made-up state with one rate, to test rounding and the premium-only basis.
oneRateTable :: TaxableBasis -> Percent -> TaxTable
oneRateTable basis rate =
  let component = unwrap (mkTaxComponent "Test levy" KindOtherLevy basis rate)
      rule = unwrap (mkRule (state "ZZ") [component])
   in setStateRule rule (unwrap (mkTaxTable []))

spec :: Spec
spec = do
  describe "state codes" $ do
    it "reads two letters, forgiving case and spaces" $ do
      mkStateCode " fl " `shouldBe` Right (state "FL")
      stateCodeText (state "tx") `shouldBe` "TX"

    it "refuses anything that is not two letters" $ do
      mkStateCode "Florida" `shouldBe` Left (StateCodeInvalid "Florida")
      mkStateCode "F1" `shouldBe` Left (StateCodeInvalid "F1")
      mkStateCode "" `shouldBe` Left (StateCodeInvalid "")

  describe "the seed table" $ do
    it "has FL, TX, CA, NY and IL" $ do
      taxTableStates defaultTaxTable `shouldBe` map state ["FL", "TX", "CA", "NY", "IL"]

    it "taxes premium plus taxable fees on every seeded line except the Illinois Fire Marshal tax" $ do
      let basisOf rule = map taxComponentBasis (stateRuleComponents rule)
      map basisOf (take 4 (taxTableRules defaultTaxTable)) `shouldBe` replicate 4 [PremiumPlusFees, PremiumPlusFees]
      map basisOf (drop 4 (taxTableRules defaultTaxTable)) `shouldBe` [[PremiumPlusFees, PremiumPlusFees, PremiumOnly]]

    it "is valid: every rule and rate passes the smart constructors" $ do
      let rebuilt rule =
            mkStateTaxRule (stateRuleState rule) (stateRuleEffectiveFrom rule) (stateRuleEffectiveTo rule)
              =<< traverse (\c -> mkTaxComponent (taxComponentName c) (taxComponentKind c) (taxComponentBasis c) (taxComponentRate c)) (stateRuleComponents rule)
      map rebuilt (taxTableRules defaultTaxTable) `shouldBe` map Right (taxTableRules defaultTaxTable)
      mkTaxTable (taxTableRules defaultTaxTable) `shouldBe` Right defaultTaxTable

    it "holds the rates as supplied" $ do
      let rates code = [percentPoints (taxComponentRate c) | c <- stateRuleComponents (unwrap (lookupStateRule defaultTaxTable (state code) testDay))]
      rates "FL" `shouldBe` [4.94, 0.06]
      rates "TX" `shouldBe` [4.85, 0.04]
      rates "CA" `shouldBe` [3.00, 0.18]
      rates "NY" `shouldBe` [3.60, 0.15]
      rates "IL" `shouldBe` [3.50, 0.04, 1.00]

  describe "taxes by state, on premium plus taxable fees" $ do
    it "FL: 4.94% tax and 0.06% FSLSO fee on 1,000,000 premium and 5,000 fees" $ do
      let statement = taxesFor "FL" 1000000 5000
      map taxLineBase (taxStatementLines statement) `shouldBe` [usd 1005000, usd 1005000]
      amounts statement `shouldBe` [usd 49647, usd 603]
      taxStatementTotal statement `shouldBe` usd 50250

    it "TX: 4.85% tax and 0.04% SLTX fee on 2,500,000" $ do
      let statement = taxesFor "TX" 2500000 0
      amounts statement `shouldBe` [usd 121250, usd 1000]
      taxStatementTotal statement `shouldBe` usd 122250

    it "CA: 3.00% tax and 0.18% SLA fee on 1,000,000" $ do
      let statement = taxesFor "CA" 1000000 0
      amounts statement `shouldBe` [usd 30000, usd 1800]
      taxStatementTotal statement `shouldBe` usd 31800

    it "NY: 3.60% tax and 0.15% ELANY fee on 1,000,000" $ do
      let statement = taxesFor "NY" 1000000 0
      amounts statement `shouldBe` [usd 36000, usd 1500]
      taxStatementTotal statement `shouldBe` usd 37500

    it "IL: tax and stamping fee on premium plus fees (1,010,000), Fire Marshal tax on premium only (1,000,000)" $ do
      let statement = taxesFor "IL" 1000000 10000
      map taxLineBase (taxStatementLines statement) `shouldBe` [usd 1010000, usd 1010000, usd 1000000]
      map taxLineBasis (taxStatementLines statement) `shouldBe` [PremiumPlusFees, PremiumPlusFees, PremiumOnly]
      amounts statement `shouldBe` [usd 35350, usd 404, usd 10000]
      map taxLineKind (taxStatementLines statement) `shouldBe` [KindSurplusLinesTax, KindStampingFee, KindFireMarshalTax]
      taxStatementTotal statement `shouldBe` usd 45754

    it "keeps each tax and fee as its own line, with its name and rate" $ do
      let statement = taxesFor "FL" 1000000 0
      map taxLineName (taxStatementLines statement) `shouldBe` ["Florida surplus lines tax", "FSLSO stamping fee"]
      map taxLineRate (taxStatementLines statement) `shouldBe` [Percent 4.94, Percent 0.06]

  describe "rounding" $ do
    it "rounds each line to the cent on the full base, then adds the rounded lines" $ do
      -- 12,345.67 at 4.94% is 609.876098 and at 0.06% is 7.407402.
      let statement = unwrap (calculate defaultTaxTable (homeIn (state "FL")) (Money 12345.67) zeroMoney)
      amounts statement `shouldBe` [Money 609.88, Money 7.41]
      taxStatementTotal statement `shouldBe` Money 617.29

    it "rounds an exact half away from zero, the same for a return premium" $ do
      -- 0.5% of 1.00 is exactly half a cent.
      let table = oneRateTable PremiumOnly (Percent 0.5)
          taxOn premium = amounts (unwrap (calculate table (homeIn (state "ZZ")) premium zeroMoney))
      taxOn (Money 1) `shouldBe` [Money 0.01]
      taxOn (Money (-1)) `shouldBe` [Money (-0.01)]

    it "gives a return premium negative taxes of the same size" $ do
      let statement = taxesFor "FL" (-1000000) 0
      amounts statement `shouldBe` [usd (-49400), usd (-600)]
      taxStatementTotal statement `shouldBe` usd (-50000)

  describe "the taxable basis of a state" $ do
    it "PremiumOnly leaves taxable fees out of the base" $ do
      let table = oneRateTable PremiumOnly (Percent 10)
          statement = unwrap (calculate table (homeIn (state "ZZ")) (usd 1000) (usd 500))
      map taxLineBase (taxStatementLines statement) `shouldBe` [usd 1000]
      amounts statement `shouldBe` [usd 100]
      map taxLineBasis (taxStatementLines statement) `shouldBe` [PremiumOnly]

    it "PremiumPlusFees adds taxable fees to the base" $ do
      let table = oneRateTable PremiumPlusFees (Percent 10)
          statement = unwrap (calculate table (homeIn (state "ZZ")) (usd 1000) (usd 500))
      map taxLineBase (taxStatementLines statement) `shouldBe` [usd 1500]
      amounts statement `shouldBe` [usd 150]

    it "lets two lines of one state use different bases" $ do
      let full = unwrap (mkTaxComponent "On both" KindSurplusLinesTax PremiumPlusFees (Percent 10))
          bare = unwrap (mkTaxComponent "On premium" KindOtherLevy PremiumOnly (Percent 10))
          table = setStateRule (unwrap (mkRule (state "ZZ") [full, bare])) (unwrap (mkTaxTable []))
          statement = unwrap (calculate table (homeIn (state "ZZ")) (usd 1000) (usd 500))
      amounts statement `shouldBe` [usd 150, usd 100]
      taxStatementGrossPremium statement `shouldBe` usd 1000
      taxStatementTaxableFees statement `shouldBe` usd 500

    it "does not accept negative fees" $ do
      calculate defaultTaxTable (homeIn (state "FL")) (usd 1000) (usd (-1))
        `shouldBe` Left (TaxableFeesCannotBeNegative (usd (-1)))

  describe "the state of filing (NRRA home state rule)" $ do
    it "is the insured's home state by default" $ do
      stateOfFiling (homeIn (state "TX")) `shouldBe` state "TX"
      taxStatementState (taxesFor "TX" 1000 0) `shouldBe` state "TX"

    it "is the override when the placement names one" $ do
      let placement = PlacementTaxState (state "TX") (Just (state "FL"))
          statement = unwrap (calculate defaultTaxTable placement (usd 1000000) zeroMoney)
      stateOfFiling placement `shouldBe` state "FL"
      taxStatementState statement `shouldBe` state "FL"
      amounts statement `shouldBe` [usd 49400, usd 600]

    it "files the whole tax in one state, never split by location" $ do
      -- One statement, one state, one set of lines: nothing is divided between states.
      let statement = taxesFor "FL" 1000000 0
      length (taxStatementLines statement) `shouldBe` 2
      taxStatementTotal statement `shouldBe` usd 50000

    it "is refused when the state of filing is not in the table" $ do
      calculate defaultTaxTable (homeIn (state "WA")) (usd 1000) zeroMoney
        `shouldBe` Left (StateNotInTable (state "WA"))

  describe "keeping the table up to date" $ do
    let washington = unwrap (mkRule (state "WA") [unwrap (mkTaxComponent "Washington surplus lines tax" KindSurplusLinesTax PremiumOnly (Percent 2))])

    it "adds a new state without touching the arithmetic" $ do
      let table = setStateRule washington defaultTaxTable
      length (taxTableStates table) `shouldBe` 6
      amounts (unwrap (calculate table (homeIn (state "WA")) (usd 1000000) zeroMoney)) `shouldBe` [usd 20000]

    it "replaces a state's rule when it is set again, keeping its place in the table" $ do
      let newFlorida = unwrap (mkRule (state "FL") [unwrap (mkTaxComponent "Florida surplus lines tax" KindSurplusLinesTax PremiumOnly (Percent 5))])
          table = setStateRule newFlorida defaultTaxTable
      taxTableStates table `shouldBe` taxTableStates defaultTaxTable
      amounts (unwrap (calculate table (homeIn (state "FL")) (usd 1000) (usd 1000))) `shouldBe` [usd 50]

    it "removes a state" $ do
      taxTableStates (removeStateRule (state "NY") defaultTaxTable) `shouldBe` map state ["FL", "TX", "CA", "IL"]

  describe "effective-dated schedules" $ do
    -- Florida's stamping fee goes from 0.06% to 0.10% on 1 July 2025.
    let changeDay = fromGregorian 2025 7 1
        dayBefore = fromGregorian 2025 6 30
        taxLine = unwrap (mkTaxComponent "Florida surplus lines tax" KindSurplusLinesTax PremiumPlusFees (Percent 4.94))
        newStamp = unwrap (mkTaxComponent "FSLSO stamping fee" KindStampingFee PremiumPlusFees (Percent 0.10))
        july2025 = unwrap (mkStateTaxRule (state "FL") changeDay Nothing [taxLine, newStamp])
        changed = setStateRule july2025 defaultTaxTable
        amountsOn table day = amounts (unwrap (calculateTaxes table (homeIn (state "FL")) day (usd 1000000) zeroMoney))

    it "gives a policy incepting before the change the old rate" $ do
      amountsOn changed dayBefore `shouldBe` [usd 49400, usd 600]
      amountsOn changed (fromGregorian 2024 1 1) `shouldBe` [usd 49400, usd 600]

    it "gives a policy incepting on or after the change the new rate" $ do
      amountsOn changed changeDay `shouldBe` [usd 49400, usd 1000]
      amountsOn changed (fromGregorian 2027 3 1) `shouldBe` [usd 49400, usd 1000]

    it "does not mind which order the versions were added in" $ do
      let reversed = unwrap (mkTaxTable (reverse (taxTableRules changed)))
      amountsOn reversed dayBefore `shouldBe` [usd 49400, usd 600]
      amountsOn reversed changeDay `shouldBe` [usd 49400, usd 1000]

    it "records the day asked about and the version used on the statement" $ do
      let statement = unwrap (calculateTaxes changed (homeIn (state "FL")) dayBefore (usd 1000) zeroMoney)
      taxStatementApplicableDate statement `shouldBe` dayBefore
      taxStatementScheduleEffectiveFrom statement `shouldBe` seedDay

    it "refuses a date before the state's earliest schedule, naming the state and date" $ do
      let early = fromGregorian 2023 12 31
      calculateTaxes defaultTaxTable (homeIn (state "FL")) early (usd 1000) zeroMoney
        `shouldBe` Left (NoScheduleInForce (state "FL") early)
      lookupStateRule defaultTaxTable (state "FL") early `shouldBe` Left (NoScheduleInForce (state "FL") early)

    it "still reports a state with no schedule at all as missing" $ do
      lookupStateRule defaultTaxTable (state "WA") testDay `shouldBe` Left (StateNotInTable (state "WA"))

    it "applies an end day inclusively, then refuses later dates with no schedule" $ do
      let lastDay = fromGregorian 2025 12 31
          closed = unwrap (mkStateTaxRule (state "ZZ") seedDay (Just lastDay) [taxLine])
          table = setStateRule closed (unwrap (mkTaxTable []))
      lookupStateRule table (state "ZZ") lastDay `shouldBe` Right closed
      lookupStateRule table (state "ZZ") (fromGregorian 2026 1 1) `shouldBe` Left (NoScheduleInForce (state "ZZ") (fromGregorian 2026 1 1))

    it "does not fall back to an older open schedule once the newest one has ended" $ do
      let ended = unwrap (mkStateTaxRule (state "FL") changeDay (Just (fromGregorian 2025 12 31)) [taxLine, newStamp])
          table = setStateRule ended defaultTaxTable
          later = fromGregorian 2026 6 1
      lookupStateRule table (state "FL") later `shouldBe` Left (NoScheduleInForce (state "FL") later)

    it "refuses a schedule that ends before it starts, and accepts a one-day schedule" $ do
      mkStateTaxRule (state "FL") changeDay (Just dayBefore) [taxLine]
        `shouldBe` Left (ScheduleEndsBeforeItStarts (state "FL") changeDay dayBefore)
      mkStateTaxRule (state "FL") changeDay (Just changeDay) [taxLine] `shouldSatisfy` isRight'

    it "refuses two versions of one state starting on the same day, but not on different days" $ do
      let sameDay = unwrap (mkStateTaxRule (state "FL") seedDay Nothing [taxLine])
      mkTaxTable (taxTableRules defaultTaxTable ++ [sameDay]) `shouldBe` Left (DuplicateStateRule (state "FL") seedDay)
      mkTaxTable (taxTableRules defaultTaxTable ++ [july2025]) `shouldSatisfy` isRight'

    it "adds a new version, and replaces a version that starts the same day" $ do
      length (taxTableRules changed) `shouldBe` 6
      let rewritten = unwrap (mkStateTaxRule (state "FL") changeDay Nothing [taxLine])
      length (taxTableRules (setStateRule rewritten changed)) `shouldBe` 6
      amountsOn (setStateRule rewritten changed) changeDay `shouldBe` [usd 49400]
      -- The older version is untouched by the replacement.
      amountsOn (setStateRule rewritten changed) dayBefore `shouldBe` [usd 49400, usd 600]

    it "lists each state once, and a state's versions newest first" $ do
      taxTableStates changed `shouldBe` map state ["FL", "TX", "CA", "NY", "IL"]
      map stateRuleEffectiveFrom (taxTableVersions changed (state "FL")) `shouldBe` [changeDay, seedDay]
      taxTableVersions changed (state "WA") `shouldBe` []

    it "removes every version of a state" $ do
      taxTableStates (removeStateRule (state "FL") changed) `shouldBe` map state ["TX", "CA", "NY", "IL"]
      length (taxTableRules (removeStateRule (state "FL") changed)) `shouldBe` 4

    it "dates every seed schedule explicitly, with no end day" $ do
      map stateRuleEffectiveFrom (taxTableRules defaultTaxTable) `shouldBe` replicate 5 seedDay
      map stateRuleEffectiveTo (taxTableRules defaultTaxTable) `shouldBe` replicate 5 Nothing

  describe "refusing bad rules" $ do
    it "refuses a line with no name, or a rate outside 0 to 100" $ do
      mkTaxComponent "  " KindStampingFee PremiumOnly (Percent 1) `shouldBe` Left TaxComponentNameMissing
      mkTaxComponent "Levy" KindStampingFee PremiumOnly (Percent 100.01) `shouldBe` Left (TaxRateOutOfRange "Levy" (Percent 100.01))
      mkTaxComponent "Levy" KindStampingFee PremiumOnly (Percent (-1)) `shouldBe` Left (TaxRateOutOfRange "Levy" (Percent (-1)))
      mkTaxComponent "Levy" KindStampingFee PremiumOnly (Percent 0) `shouldSatisfy` isRight'

    it "refuses a state with no lines, or two lines of the same name" $ do
      mkRule (state "WA") [] `shouldBe` Left (NoTaxComponents (state "WA"))
      let levy = unwrap (mkTaxComponent "Levy" KindOtherLevy PremiumOnly (Percent 1))
      mkRule (state "WA") [levy, levy] `shouldBe` Left (DuplicateTaxComponent (state "WA") "Levy")

    it "refuses a table with the same state twice" $ do
      let rules = taxTableRules defaultTaxTable
      mkTaxTable (rules ++ take 1 rules) `shouldBe` Left (DuplicateStateRule (state "FL") seedDay)

  describe "labels" $ do
    it "names the two bases" $ do
      taxableBasisLabel PremiumOnly `shouldBe` "gross placed premium"
      taxableBasisLabel PremiumPlusFees `shouldBe` "gross placed premium plus taxable fees"

isRight' :: Either a b -> Bool
isRight' result = case result of
  Right _ -> True
  Left _ -> False
