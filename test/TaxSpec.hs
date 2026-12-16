{-# LANGUAGE OverloadedStrings #-}

-- | Tests for surplus lines tax and stamping fees. Every figure is worked by hand.
module TaxSpec (spec) where

import Data.Text (Text)
import Test.Hspec
import TestHelpers (unwrap)
import Workbench.Money
import Workbench.Tax

state :: Text -> StateCode
state code = unwrap (mkStateCode code)

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

-- | A placement whose insured is based in the given state, filed there.
homeIn :: StateCode -> PlacementTaxState
homeIn home = PlacementTaxState home Nothing

-- | The tax and fee lines as (name, amount).
amounts :: TaxStatement -> [Money]
amounts = map taxLineAmount . taxStatementLines

taxesFor :: Text -> Integer -> Integer -> TaxStatement
taxesFor code premium fees =
  unwrap (calculateTaxes defaultTaxTable (homeIn (state code)) (usd premium) (usd fees))

-- | A made-up state with one rate, to test rounding and the premium-only basis.
oneRateTable :: TaxableBasis -> Percent -> TaxTable
oneRateTable basis rate =
  let component = unwrap (mkTaxComponent "Test levy" KindOtherLevy rate)
      rule = unwrap (mkStateTaxRule (state "ZZ") basis [component])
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

    it "taxes the premium plus taxable fees in every seeded state" $ do
      map stateRuleBasis (taxTableRules defaultTaxTable) `shouldBe` replicate 5 PremiumPlusFees

    it "is valid: every rule and rate passes the smart constructors" $ do
      let rebuilt rule =
            mkStateTaxRule (stateRuleState rule) (stateRuleBasis rule)
              =<< traverse (\c -> mkTaxComponent (taxComponentName c) (taxComponentKind c) (taxComponentRate c)) (stateRuleComponents rule)
      map rebuilt (taxTableRules defaultTaxTable) `shouldBe` map Right (taxTableRules defaultTaxTable)
      mkTaxTable (taxTableRules defaultTaxTable) `shouldBe` Right defaultTaxTable

    it "holds the rates as supplied" $ do
      let rates code = [percentPoints (taxComponentRate c) | c <- stateRuleComponents (unwrap (lookupStateRule defaultTaxTable (state code)))]
      rates "FL" `shouldBe` [4.94, 0.06]
      rates "TX" `shouldBe` [4.85, 0.04]
      rates "CA" `shouldBe` [3.00, 0.18]
      rates "NY" `shouldBe` [3.60, 0.15]
      rates "IL" `shouldBe` [3.50, 0.04, 1.00]

  describe "taxes by state, on premium plus taxable fees" $ do
    it "FL: 4.94% tax and 0.06% FSLSO fee on 1,000,000 premium and 5,000 fees" $ do
      let statement = taxesFor "FL" 1000000 5000
      taxStatementBase statement `shouldBe` usd 1005000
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

    it "IL: 3.50% tax, 0.04% stamping fee and 1.00% Fire Marshal tax on 1,010,000" $ do
      let statement = taxesFor "IL" 1000000 10000
      taxStatementBase statement `shouldBe` usd 1010000
      amounts statement `shouldBe` [usd 35350, usd 404, usd 10100]
      map taxLineKind (taxStatementLines statement) `shouldBe` [KindSurplusLinesTax, KindStampingFee, KindFireMarshalTax]
      taxStatementTotal statement `shouldBe` usd 45854

    it "keeps each tax and fee as its own line, with its name and rate" $ do
      let statement = taxesFor "FL" 1000000 0
      map taxLineName (taxStatementLines statement) `shouldBe` ["Florida surplus lines tax", "FSLSO stamping fee"]
      map taxLineRate (taxStatementLines statement) `shouldBe` [Percent 4.94, Percent 0.06]

  describe "rounding" $ do
    it "rounds each line to the cent on the full base, then adds the rounded lines" $ do
      -- 12,345.67 at 4.94% is 609.876098 and at 0.06% is 7.407402.
      let statement = unwrap (calculateTaxes defaultTaxTable (homeIn (state "FL")) (Money 12345.67) zeroMoney)
      amounts statement `shouldBe` [Money 609.88, Money 7.41]
      taxStatementTotal statement `shouldBe` Money 617.29

    it "rounds an exact half away from zero, the same for a return premium" $ do
      -- 0.5% of 1.00 is exactly half a cent.
      let table = oneRateTable PremiumOnly (Percent 0.5)
          taxOn premium = amounts (unwrap (calculateTaxes table (homeIn (state "ZZ")) premium zeroMoney))
      taxOn (Money 1) `shouldBe` [Money 0.01]
      taxOn (Money (-1)) `shouldBe` [Money (-0.01)]

    it "gives a return premium negative taxes of the same size" $ do
      let statement = taxesFor "FL" (-1000000) 0
      amounts statement `shouldBe` [usd (-49400), usd (-600)]
      taxStatementTotal statement `shouldBe` usd (-50000)

  describe "the taxable basis of a state" $ do
    it "PremiumOnly leaves taxable fees out of the base" $ do
      let table = oneRateTable PremiumOnly (Percent 10)
          statement = unwrap (calculateTaxes table (homeIn (state "ZZ")) (usd 1000) (usd 500))
      taxStatementBase statement `shouldBe` usd 1000
      amounts statement `shouldBe` [usd 100]
      taxStatementBasis statement `shouldBe` PremiumOnly

    it "PremiumPlusFees adds taxable fees to the base" $ do
      let table = oneRateTable PremiumPlusFees (Percent 10)
          statement = unwrap (calculateTaxes table (homeIn (state "ZZ")) (usd 1000) (usd 500))
      taxStatementBase statement `shouldBe` usd 1500
      amounts statement `shouldBe` [usd 150]

    it "does not accept negative fees" $ do
      calculateTaxes defaultTaxTable (homeIn (state "FL")) (usd 1000) (usd (-1))
        `shouldBe` Left (TaxableFeesCannotBeNegative (usd (-1)))

  describe "the state of filing (NRRA home state rule)" $ do
    it "is the insured's home state by default" $ do
      stateOfFiling (homeIn (state "TX")) `shouldBe` state "TX"
      taxStatementState (taxesFor "TX" 1000 0) `shouldBe` state "TX"

    it "is the override when the placement names one" $ do
      let placement = PlacementTaxState (state "TX") (Just (state "FL"))
          statement = unwrap (calculateTaxes defaultTaxTable placement (usd 1000000) zeroMoney)
      stateOfFiling placement `shouldBe` state "FL"
      taxStatementState statement `shouldBe` state "FL"
      amounts statement `shouldBe` [usd 49400, usd 600]

    it "files the whole tax in one state, never split by location" $ do
      -- One statement, one state, one set of lines: nothing is divided between states.
      let statement = taxesFor "FL" 1000000 0
      length (taxStatementLines statement) `shouldBe` 2
      taxStatementTotal statement `shouldBe` usd 50000

    it "is refused when the state of filing is not in the table" $ do
      calculateTaxes defaultTaxTable (homeIn (state "WA")) (usd 1000) zeroMoney
        `shouldBe` Left (StateNotInTable (state "WA"))

  describe "keeping the table up to date" $ do
    let washington = unwrap (mkStateTaxRule (state "WA") PremiumOnly [unwrap (mkTaxComponent "Washington surplus lines tax" KindSurplusLinesTax (Percent 2))])

    it "adds a new state without touching the arithmetic" $ do
      let table = setStateRule washington defaultTaxTable
      length (taxTableStates table) `shouldBe` 6
      amounts (unwrap (calculateTaxes table (homeIn (state "WA")) (usd 1000000) zeroMoney)) `shouldBe` [usd 20000]

    it "replaces a state's rule when it is set again, keeping its place in the table" $ do
      let newFlorida = unwrap (mkStateTaxRule (state "FL") PremiumOnly [unwrap (mkTaxComponent "Florida surplus lines tax" KindSurplusLinesTax (Percent 5))])
          table = setStateRule newFlorida defaultTaxTable
      taxTableStates table `shouldBe` taxTableStates defaultTaxTable
      amounts (unwrap (calculateTaxes table (homeIn (state "FL")) (usd 1000) (usd 1000))) `shouldBe` [usd 50]

    it "removes a state" $ do
      taxTableStates (removeStateRule (state "NY") defaultTaxTable) `shouldBe` map state ["FL", "TX", "CA", "IL"]

  describe "refusing bad rules" $ do
    it "refuses a line with no name, or a rate outside 0 to 100" $ do
      mkTaxComponent "  " KindStampingFee (Percent 1) `shouldBe` Left TaxComponentNameMissing
      mkTaxComponent "Levy" KindStampingFee (Percent 100.01) `shouldBe` Left (TaxRateOutOfRange "Levy" (Percent 100.01))
      mkTaxComponent "Levy" KindStampingFee (Percent (-1)) `shouldBe` Left (TaxRateOutOfRange "Levy" (Percent (-1)))
      mkTaxComponent "Levy" KindStampingFee (Percent 0) `shouldSatisfy` isRight'

    it "refuses a state with no lines, or two lines of the same name" $ do
      mkStateTaxRule (state "WA") PremiumOnly [] `shouldBe` Left (NoTaxComponents (state "WA"))
      let levy = unwrap (mkTaxComponent "Levy" KindOtherLevy (Percent 1))
      mkStateTaxRule (state "WA") PremiumOnly [levy, levy] `shouldBe` Left (DuplicateTaxComponent (state "WA") "Levy")

    it "refuses a table with the same state twice" $ do
      let rules = taxTableRules defaultTaxTable
      mkTaxTable (rules ++ take 1 rules) `shouldBe` Left (DuplicateStateRule (state "FL"))

  describe "labels" $ do
    it "names the two bases" $ do
      taxableBasisLabel PremiumOnly `shouldBe` "gross placed premium"
      taxableBasisLabel PremiumPlusFees `shouldBe` "gross placed premium plus taxable fees"

isRight' :: Either a b -> Bool
isRight' result = case result of
  Right _ -> True
  Left _ -> False
