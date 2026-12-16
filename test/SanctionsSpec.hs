{-# LANGUAGE OverloadedStrings #-}

-- | Tests for sanctions screening and the decision path.
module SanctionsSpec (spec) where

import qualified Data.Text as T
import Data.Time (Day, fromGregorian)
import Test.Hspec
import TestHelpers (testUser, unwrap)
import Workbench.Permissions
import Workbench.Sanctions

today :: Day
today = fromGregorian 2026 12 15

compliance, broker :: User
compliance = testUser 4 "Whitlock" Compliance
broker = testUser 1 "Briscoe" Broker

screener :: Screener
screener = simulatedScreener simulatedWatchlist

cleanBroker :: Party
cleanBroker = Party "Hartley Brokers" "1 Fleet St" "London" "United Kingdom"

insuredNamed :: T.Text -> Party
insuredNamed name = Party name "10 Main St" "Dallas" "United States"

partiesFor :: T.Text -> ClientParties
partiesFor name = ClientParties False cleanBroker (insuredNamed name)

openMatch :: ScreeningRecord
openMatch = unwrap (screenPlacement screener "SIM-SCR-000001" (partiesFor "Watchlist Test Holdings Ltd"))

spec :: Spec
spec = do
  describe "what must be captured before screening" $ do
    it "needs nothing more from a complete placement" $ do
      screeningGaps (partiesFor "Harrowgate Estates Trust") `shouldBe` []

    it "needs the broker's name and country, and the insured's name, street and country" $ do
      let blank = Party "" "" "" ""
      screeningGaps (ClientParties False blank blank)
        `shouldBe` [ BrokerNameMissing
                   , BrokerCountryMissing
                   , InsuredNameMissing
                   , InsuredStreetMissing
                   , InsuredCountryMissing
                   ]

    it "needs only the insured for a direct client" $ do
      let blank = Party "" "" "" ""
      screeningGaps (ClientParties True blank (insuredNamed "Direct Client Inc")) `shouldBe` []

    it "treats a name of spaces as missing" $ do
      screeningGaps (partiesFor "   ") `shouldBe` [InsuredNameMissing]

  describe "the simulated provider" $ do
    it "returns a potential match for a watchlist name" $ do
      case screeningStatus openMatch of
        PotentialMatch [hit] -> do
          hitParty hit `shouldBe` OriginalInsured
          hitEntry hit `shouldBe` "Watchlist Test"
          hitScore hit `shouldBe` 92
        other -> expectationFailure ("expected one potential hit, got " ++ show other)

    it "ignores capital letters" $ do
      let record = unwrap (screenPlacement screener "SIM-SCR-000002" (partiesFor "ORRIN BAY LOGISTICS"))
      sanctionsBlock (screeningStatus record) `shouldBe` Just OpenMatchBlocks

    it "returns no match for an ordinary name" $ do
      let record = unwrap (screenPlacement screener "SIM-SCR-000003" (partiesFor "Harrowgate Estates Trust"))
      screeningStatus record `shouldBe` NoMatch

    it "screens the producing broker too" $ do
      let parties = ClientParties False (cleanBroker {partyName = "Marlpit Brokers"}) (insuredNamed "Harrowgate")
          record = unwrap (screenPlacement screener "SIM-SCR-000004" parties)
      case screeningStatus record of
        PotentialMatch [hit] -> hitParty hit `shouldBe` ProducingBroker
        other -> expectationFailure ("expected a broker hit, got " ++ show other)

    it "does not screen a broker on a direct client placement" $ do
      let parties = ClientParties True (cleanBroker {partyName = "Marlpit Brokers"}) (insuredNamed "Harrowgate")
          record = unwrap (screenPlacement screener "SIM-SCR-000005" parties)
      screeningStatus record `shouldBe` NoMatch

    it "refuses to run until the parties are captured, and says what is missing" $ do
      screenPlacement screener "SIM-SCR-000006" (partiesFor "") `shouldBe` Left [InsuredNameMissing]

  describe "changing a screened party" $ do
    it "keeps the record when nothing changed" $ do
      updateParties screener "SIM-SCR-000099" (partiesFor "Watchlist Test Holdings Ltd") openMatch
        `shouldBe` Right openMatch

    it "screens again, under a new reference, when a name changes" $ do
      let renamed = unwrap (updateParties screener "SIM-SCR-000010" (partiesFor "Harrowgate Estates Trust") openMatch)
      screeningStatus renamed `shouldBe` NoMatch
      screeningReference renamed `shouldBe` "SIM-SCR-000010"

    it "throws away an earlier decision when an address changes" $ do
      let cleared = unwrap (decideMatch defaultPermissions compliance FalsePositive "Different company" today openMatch)
          moved = (partiesFor "Watchlist Test Holdings Ltd") {partiesOriginalInsured = (insuredNamed "Watchlist Test Holdings Ltd") {partyStreet = "99 Other Rd"}}
          again = unwrap (updateParties screener "SIM-SCR-000011" moved cleared)
      sanctionsBlock (screeningStatus again) `shouldBe` Just OpenMatchBlocks

    it "starts a renewal unscreened" $ do
      statusForRenewal `shouldBe` NotScreened

  describe "deciding a match" $ do
    it "lets Compliance clear a match as a false positive, with a reason" $ do
      let cleared = unwrap (decideMatch defaultPermissions compliance FalsePositive "  Different company  " today openMatch)
      case screeningStatus cleared of
        MatchCleared _ decision -> do
          decisionBy decision `shouldBe` UserId 4
          decisionAt decision `shouldBe` today
          decisionReason decision `shouldBe` "Different company"
        other -> expectationFailure ("expected a cleared match, got " ++ show other)
      sanctionsBlock (screeningStatus cleared) `shouldBe` Nothing
      sanctionsCheckComplete (screeningStatus cleared) `shouldBe` True

    it "lets Compliance confirm a match, which blocks for good" $ do
      let confirmed = unwrap (decideMatch defaultPermissions compliance ConfirmMatch "Same entity" today openMatch)
      sanctionsBlock (screeningStatus confirmed) `shouldBe` Just ConfirmedMatchBlocks
      sanctionsCheckComplete (screeningStatus confirmed) `shouldBe` False

    it "refuses a Broker" $ do
      decideMatch defaultPermissions broker FalsePositive "Looks fine" today openMatch
        `shouldBe` Left NotAllowedToDecide

    it "refuses a decision with no reason" $ do
      decideMatch defaultPermissions compliance FalsePositive "   " today openMatch
        `shouldBe` Left ReasonRequired

    it "refuses a decision when there is no open match" $ do
      let clear = unwrap (screenPlacement screener "SIM-SCR-000012" (partiesFor "Harrowgate"))
      decideMatch defaultPermissions compliance FalsePositive "x" today clear `shouldBe` Left NoOpenMatch

    it "cannot be decided twice" $ do
      let cleared = unwrap (decideMatch defaultPermissions compliance FalsePositive "x" today openMatch)
      decideMatch defaultPermissions compliance ConfirmMatch "y" today cleared `shouldBe` Left NoOpenMatch

    it "keeps a reason to 300 characters" $ do
      let long = T.replicate 400 "a"
          cleared = unwrap (decideMatch defaultPermissions compliance FalsePositive long today openMatch)
      case screeningStatus cleared of
        MatchCleared _ decision -> T.length (decisionReason decision) `shouldBe` 300
        other -> expectationFailure ("expected a cleared match, got " ++ show other)

  describe "what the status means" $ do
    it "blocks Final and Bound only for an open or confirmed match" $ do
      sanctionsBlock NotScreened `shouldBe` Nothing
      sanctionsBlock NoMatch `shouldBe` Nothing
      sanctionsBlock (screeningStatus openMatch) `shouldBe` Just OpenMatchBlocks

    it "raises a review task only for an open match" $ do
      needsReviewTask (screeningStatus openMatch) `shouldBe` True
      needsReviewTask NoMatch `shouldBe` False
      needsReviewTask NotScreened `shouldBe` False

    it "counts a clean screening as the checklist item done" $ do
      sanctionsCheckComplete NoMatch `shouldBe` True
      sanctionsCheckComplete NotScreened `shouldBe` False
      sanctionsCheckComplete (screeningStatus openMatch) `shouldBe` False

    it "labels each status" $ do
      statusLabel NotScreened `shouldBe` "Not yet screened"
      statusLabel (screeningStatus openMatch) `shouldBe` "Potential match"
