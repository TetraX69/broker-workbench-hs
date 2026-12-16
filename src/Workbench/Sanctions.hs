{-# LANGUAGE OverloadedStrings #-}

-- | Sanctions screening of the parties to a placement, and the decision
-- path when a screening returns a potential match.
--
-- Insurance view: before a placement is finalised or bound, the producing
-- broker and the original insured are screened against a sanctions list.
--
-- * A potential match does NOT stop the placement moving through its
--   stages. It blocks "Mark grid Final" and "Bound confirmation" until a
--   user whose role may decide it (Compliance, by default) clears it as a
--   false positive, with a reason.
-- * A confirmed match blocks Final and Bound for good, but does not close
--   the placement.
-- * Insurers are not screened.
-- * Changing a screened party's name or address throws the old result
--   away and screens again. A renewal is screened afresh: a cleared match
--   on last year's record does not carry over.
--
-- Haskell view: the screening provider is just a function (a 'Screener')
-- handed in by the caller. The simulated provider below stands in for a
-- real vendor, so everything here is pure and easy to test.
module Workbench.Sanctions
  ( -- * Parties
    Party (..)
  , ClientParties (..)
  , PartyKind (..)
  , ScreeningGap (..)
  , screeningGaps
    -- * Providers
  , Hit (..)
  , Screener
  , simulatedWatchlist
  , simulatedScreener
    -- * Screening results
  , ScreeningStatus (..)
  , ScreeningRecord (..)
  , screenPlacement
  , updateParties
  , statusForRenewal
    -- * Deciding a match
  , MatchDecision (..)
  , Decision (..)
  , SanctionsError (..)
  , decideMatch
    -- * What the status means
  , SanctionsBlock (..)
  , sanctionsBlock
  , needsReviewTask
  , sanctionsCheckComplete
  , statusLabel
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Workbench.Permissions

-- | Which party is being screened.
data PartyKind
  = ProducingBroker
  | OriginalInsured
  deriving (Eq, Show)

-- | A party as captured on the Client and insureds tab.
data Party = Party
  { partyName :: Text
  , partyStreet :: Text
  , partyCity :: Text
  , partyCountry :: Text
  }
  deriving (Eq, Show)

-- | Both parties of a placement. For a direct client there is no
-- producing broker and only the insured is screened.
data ClientParties = ClientParties
  { partiesDirectClient :: Bool
  , partiesProducingBroker :: Party
  , partiesOriginalInsured :: Party
  }
  deriving (Eq, Show)

-- | What is still missing before screening can start by itself.
data ScreeningGap
  = BrokerNameMissing
  | BrokerCountryMissing
  | InsuredNameMissing
  | InsuredStreetMissing
  | InsuredCountryMissing
  deriving (Eq, Show)

-- | What must be captured before screening runs. The producing broker needs
-- a name and a country; the original insured needs a name, a street and a
-- country. A direct client needs only the insured.
screeningGaps :: ClientParties -> [ScreeningGap]
screeningGaps parties = brokerGaps ++ insuredGaps
  where
    broker :: Party
    broker = partiesProducingBroker parties

    insured :: Party
    insured = partiesOriginalInsured parties

    brokerGaps :: [ScreeningGap]
    brokerGaps =
      if partiesDirectClient parties
        then []
        else
          [BrokerNameMissing | isBlank (partyName broker)]
            ++ [BrokerCountryMissing | isBlank (partyCountry broker)]

    insuredGaps :: [ScreeningGap]
    insuredGaps =
      [InsuredNameMissing | isBlank (partyName insured)]
        ++ [InsuredStreetMissing | isBlank (partyStreet insured)]
        ++ [InsuredCountryMissing | isBlank (partyCountry insured)]

isBlank :: Text -> Bool
isBlank value = T.null (T.strip value)

-- | The parties actually sent to the provider.
partiesToScreen :: ClientParties -> [(PartyKind, Party)]
partiesToScreen parties =
  if partiesDirectClient parties
    then [(OriginalInsured, partiesOriginalInsured parties)]
    else
      [ (ProducingBroker, partiesProducingBroker parties)
      , (OriginalInsured, partiesOriginalInsured parties)
      ]

-- | One possible match returned by a provider.
data Hit = Hit
  { hitParty :: PartyKind
  , hitName :: Text
  -- ^ The name as captured on the placement.
  , hitEntry :: Text
  -- ^ The watchlist entry it resembles.
  , hitScore :: Int
  -- ^ The provider's confidence, out of 100 (a count, not money).
  }
  deriving (Eq, Show)

-- | A screening provider: parties in, possible matches out.
type Screener = [(PartyKind, Party)] -> [Hit]

-- | The invented names the simulated provider treats as a match. Typing
-- "Watchlist Test" into a party name triggers one by hand.
simulatedWatchlist :: [Text]
simulatedWatchlist = ["Orrin Bay", "Marlpit", "Lindisvale", "Watchlist Test"]

-- | A stand-in provider: a party whose name contains a watchlist entry
-- (ignoring capital letters) is a potential match.
simulatedScreener :: [Text] -> Screener
simulatedScreener watchlist screened =
  [ Hit kind (partyName party) entry 92
  | (kind, party) <- screened
  , entry <- watchlist
  , not (isBlank entry)
  , T.toLower entry `T.isInfixOf` T.toLower (partyName party)
  ]

-- | Where a placement stands on sanctions.
data ScreeningStatus
  = NotScreened
  | NoMatch
  | PotentialMatch [Hit]
  | MatchCleared [Hit] Decision
  | MatchConfirmed [Hit] Decision
  deriving (Eq, Show)

-- | The result kept on the placement, with the parties it was run on, so a
-- later change to a name or address is noticed.
data ScreeningRecord = ScreeningRecord
  { screeningReference :: Text
  -- ^ The provider's reference for the run, e.g. @SIM-SCR-000001@.
  , screeningStatus :: ScreeningStatus
  , screeningParties :: ClientParties
  }
  deriving (Eq, Show)

-- | Run screening. It refuses to run until both parties are captured, and
-- says what is missing.
screenPlacement :: Screener -> Text -> ClientParties -> Either [ScreeningGap] ScreeningRecord
screenPlacement screener reference parties =
  case screeningGaps parties of
    [] ->
      Right
        ScreeningRecord
          { screeningReference = reference
          , screeningStatus = outcome (screener (partiesToScreen parties))
          , screeningParties = parties
          }
    gaps -> Left gaps
  where
    outcome :: [Hit] -> ScreeningStatus
    outcome hits = if null hits then NoMatch else PotentialMatch hits

-- | The parties were edited. If a name, address or the direct-client
-- setting changed, the old result (and any decision on it) is discarded and
-- screening runs again under a new reference. If nothing changed, the
-- record stands.
updateParties :: Screener -> Text -> ClientParties -> ScreeningRecord -> Either [ScreeningGap] ScreeningRecord
updateParties screener newReference newParties oldRecord =
  if newParties == screeningParties oldRecord
    then Right oldRecord
    else screenPlacement screener newReference newParties

-- | A renewal starts unscreened, whatever last year's record said.
statusForRenewal :: ScreeningStatus
statusForRenewal = NotScreened

-- | What a user can decide about an open match.
data MatchDecision
  = FalsePositive
  | ConfirmMatch
  deriving (Eq, Show)

-- | A decision, kept with who made it, when and why.
data Decision = Decision
  { decisionBy :: UserId
  , decisionAt :: Day
  , decisionReason :: Text
  }
  deriving (Eq, Show)

-- | Why a decision was refused.
data SanctionsError
  = NotAllowedToDecide
  | ReasonRequired
  | NoOpenMatch
  deriving (Eq, Show)

-- | Clear an open match as a false positive, or confirm it. It needs the
-- "Decide a sanctions match" permission and a reason (kept to 300
-- characters). Only an open (potential) match can be decided.
decideMatch :: PermissionGrid -> User -> MatchDecision -> Text -> Day -> ScreeningRecord -> Either SanctionsError ScreeningRecord
decideMatch grid user kind reason today record = do
  if userMay grid user DecideSanctionsMatch
    then Right ()
    else Left NotAllowedToDecide
  let cleanReason = T.take 300 (T.strip reason)
  if T.null cleanReason
    then Left ReasonRequired
    else Right ()
  case screeningStatus record of
    PotentialMatch hits -> do
      let decision = Decision (userId user) today cleanReason
          newStatus =
            case kind of
              FalsePositive -> MatchCleared hits decision
              ConfirmMatch -> MatchConfirmed hits decision
      Right record {screeningStatus = newStatus}
    _ -> Left NoOpenMatch

-- | What stops Mark grid Final and Bound confirmation.
data SanctionsBlock
  = OpenMatchBlocks
  | ConfirmedMatchBlocks
  deriving (Eq, Show)

-- | Is the placement blocked from Final and Bound by sanctions? Not
-- screening yet blocks nothing here; the stage gate at Client Intake is
-- what makes sure screening has run.
sanctionsBlock :: ScreeningStatus -> Maybe SanctionsBlock
sanctionsBlock status =
  case status of
    PotentialMatch _ -> Just OpenMatchBlocks
    MatchConfirmed _ _ -> Just ConfirmedMatchBlocks
    _ -> Nothing

-- | An open match raises a "Sanctions review" task for Compliance.
needsReviewTask :: ScreeningStatus -> Bool
needsReviewTask status =
  case status of
    PotentialMatch _ -> True
    _ -> False

-- | The checklist item "Sanctions Check Completed" is Done when screening
-- found nothing or Compliance cleared the match.
sanctionsCheckComplete :: ScreeningStatus -> Bool
sanctionsCheckComplete status =
  case status of
    NoMatch -> True
    MatchCleared _ _ -> True
    _ -> False

-- | The words shown in the record header.
statusLabel :: ScreeningStatus -> Text
statusLabel status =
  case status of
    NotScreened -> "Not yet screened"
    NoMatch -> "Clear"
    PotentialMatch _ -> "Potential match"
    MatchCleared _ _ -> "Match cleared"
    MatchConfirmed _ _ -> "Match confirmed"
