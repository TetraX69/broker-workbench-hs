{-# LANGUAGE OverloadedStrings #-}

-- | Fixtures shared by the post-bind specs: a Bound policy period with two
-- MRCs, the people who work on it, and helpers that drive an endorsement
-- through its whole life.
module PostBindSupport
  ( today
  , inception
  , expiry
  , grid
  , raiser
  , reviewer
  , confirmer
  , readOnlyUser
  , placement
  , mrc1
  , mrc2
  , mrc3
  , line1a
  , line1b
  , line2a
  , allLineIds
  , signed
  , bound1
  , bound2
  , bound2InCad
  , raiseContext
  , wordingRequest
  , cancellationRequest
  , moneyOf
  , additional
  , returned
  , raiseAs
  , agreeEndorsement
  , raiseAndAgree
  , raiseOnly
  ) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import TestHelpers (testUser, unwrap)
import Workbench.Currency
import Workbench.Gates
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Line
import Workbench.Money
import Workbench.Permissions
import Workbench.PostBind
import Workbench.PostBind.InForce
import Workbench.Pricing
import Workbench.Sanctions

today, inception, expiry :: Day
today = fromGregorian 2026 6 1
inception = fromGregorian 2026 1 1
expiry = fromGregorian 2026 12 31

grid :: PermissionGrid
grid = defaultPermissions

-- | The Broker who raises changes, an Account Executive who reviews, an
-- Account Manager who confirms, and a Read only user.
raiser, reviewer, confirmer, readOnlyUser :: User
raiser = testUser 1 "Briscoe" Broker
reviewer = testUser 2 "Palmer" AccountExecutive
confirmer = testUser 3 "Quinn" AccountManager
readOnlyUser = testUser 5 "Sanders" ReadOnly

placement :: PlacementId
placement = PlacementId "SC-000036-P01"

mrc1, mrc2, mrc3 :: MrcId
mrc1 = MrcId "SC-000036-P01-M01"
mrc2 = MrcId "SC-000036-P01-M02"
mrc3 = MrcId "SC-000036-P01-M03"

-- | A line written and signed at the same share.
signed :: Text -> LineRole -> Rational -> Line
signed market role share =
  let line = unwrap (mkLine market role (Percent (fromRational share)))
   in unwrap (setSignedShare False (Percent (fromRational share)) line)

line1a, line1b, line2a :: LineId
line1a = LineId "SC-000036-P01-M01-L01"
line1b = LineId "SC-000036-P01-M01-L02"
line2a = LineId "SC-000036-P01-M02-L01"

-- | Every line reference a test may tick or change.
allLineIds :: [LineId]
allLineIds = [line1a, line1b, line2a]

-- | M01: $25m xs $25m, premium 1,000,000, brokerage 10%, signed 60% and 40%.
bound1 :: BoundMrc
bound1 =
  boundMrcFrom
    mrc1
    USD
    (unwrap (mkLayer ExcessOfLoss (Money 25000000) (Money 25000000)))
    (Percent 100)
    (unwrap (mkMrcTerms (Money 1000000) (Percent 10)))
    [(line1a, signed "Lead Syndicate" LeadLine 60), (line1b, signed "Follow Co" FollowLine 40)]

-- | M02: $10m primary, premium 500,000, brokerage 20%, one carrier at 100%.
bound2 :: BoundMrc
bound2 =
  boundMrcFrom
    mrc2
    USD
    (unwrap (mkLayer Primary (Money 10000000) (Money 0)))
    (Percent 100)
    (unwrap (mkMrcTerms (Money 500000) (Percent 20)))
    [(line2a, signed "Solo Insurer" LeadLine 100)]

-- | The same MRC in Canadian dollars, to test mixed currencies.
bound2InCad :: BoundMrc
bound2InCad = bound2 {boundMrcCurrency = CAD}

-- | A Bound, in-force period with both MRCs open to change.
raiseContext :: RaiseContext
raiseContext =
  RaiseContext
    { raiseToday = today
    , raisePeriodStatus = Just InForce
    , raiseInception = inception
    , raiseExpiryInForce = expiry
    , raiseBoundMrcs = [mrc1, mrc2]
    , raiseFirmTypes = ["Loss payee notation"]
    }

-- | A wording change on the MRCs given.
wordingRequest :: [MrcId] -> ChangeRequest
wordingRequest mrcs =
  ChangeRequest
    { requestType = EndorseWording
    , requestDescription = "Named insured clause corrected"
    , requestReason = "Typing error in the slip"
    , requestEffective = fromGregorian 2026 5 1
    , requestDetail = ChangeNone
    , requestCancelLevel = CancelOneMrc
    , requestMrcs = mrcs
    }

-- | A cancellation effective 1 August 2026.
cancellationRequest :: CancelLevel -> [MrcId] -> ChangeRequest
cancellationRequest level mrcs =
  (wordingRequest mrcs)
    { requestType = EndorseCancellation
    , requestDescription = "Cancel"
    , requestReason = "Insured sold the risk"
    , requestEffective = fromGregorian 2026 8 1
    , requestCancelLevel = level
    }

moneyOf :: Integer -> Money
moneyOf amount = Money (fromInteger amount)

additional, returned :: Integer -> EndorsementPremium
additional amount = unwrap (additionalPremium (moneyOf amount))
returned amount = unwrap (returnPremium (moneyOf amount))

-- | Raise a change as the given user.
raiseAs :: User -> PostBindRecord -> ChangeRequest -> Either PostBindError (Change, PostBindRecord)
raiseAs user record request = raiseChange grid user raiseContext request record

-- | Raise as the usual raiser, expecting success.
raiseOnly :: PostBindRecord -> ChangeRequest -> (Change, PostBindRecord)
raiseOnly record request = unwrap (raiseAs raiser record request)

-- | Take one endorsement through edit, submit, review and confirmation.
agreeEndorsement :: [EndorsementEdit] -> EndorsementId -> PostBindRecord -> PostBindRecord
agreeEndorsement edits wanted record0 =
  let edited = foldl (\record edit -> unwrap (editEndorsement grid raiser allLineIds wanted edit record)) record0 (SetBasis LeaderOnly : edits)
      submitted = unwrap (submitEndorsement grid raiser expiry wanted edited)
      reviewed = unwrap (reviewEndorsement grid reviewer today wanted submitted)
   in unwrap (confirmEndorsement grid confirmer today PlatformPPL NoMatch wanted reviewed)

-- | Raise a change and agree every endorsement under it. The function gives
-- the edits for each endorsement (so each MRC can get its own premium).
raiseAndAgree :: PostBindRecord -> ChangeRequest -> (MrcId -> [EndorsementEdit]) -> (Change, PostBindRecord)
raiseAndAgree record request editsFor =
  let (change, raised) = raiseOnly record request
      agreedRecord =
        foldl
          (\current endorsement -> agreeEndorsement (editsFor (endorsementMrc endorsement)) (endorsementId endorsement) current)
          raised
          (changeEndorsements change)
      refreshed = case [c | c <- postBindChanges agreedRecord, changeId c == changeId change] of
        (found : _) -> found
        [] -> change
   in (refreshed, agreedRecord)
