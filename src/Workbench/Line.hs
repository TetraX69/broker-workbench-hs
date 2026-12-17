{-# LANGUAGE OverloadedStrings #-}

-- | Market lines: one insurer's share of one MRC.
--
-- Insurance view: a line is a carrier's /written/ share of a layer (what it
-- offers to take) and its /signed/ share (what it is finally given). A
-- carrier can never sign more than it wrote, and it cannot sign an
-- indication (a non-firm quote) or a quote whose validity has lapsed.
--
-- The rule "signed is never more than written" is held by this module, not
-- left to callers: the fields are private, and every function that changes a
-- share checks it. The prototype let a hand-typed signed share exceed the
-- written share; here that cannot be built.
--
-- Brokerage and premium belong to the MRC, not to the line: a Follow line
-- uses the premium and brokerage of its Lead (see "Workbench.Pricing").
--
-- A line arrives by one of two channels. A /typed/ line is keyed in by the
-- broker, who can change any of its terms. An /API/ line is the insurer's own
-- reply to a quote request (spec 5.14): its commercial terms (written share,
-- role, brokerage, premium, valid-until date) are the insurer's, so they are
-- locked. The broker can still change its status (firm, indication, NTU) and
-- sign it up to the written share. A change to the terms comes only from the
-- insurer, as a new reply.
module Workbench.Line
  ( -- * Lines
    LineRole (..)
  , Firmness (..)
  , LineStatus (..)
  , LineChannel (..)
  , LockedTerm (..)
  , Line
  , LineError (..)
  , NoSignReason (..)
    -- * Building and reading
  , mkLine
  , mkApiLine
  , lineChannel
  , lineFirmConfirmation
  , lineMarket
  , lineRole
  , lineWritten
  , lineSigned
  , lineSignedByHand
  , lineFirmness
  , lineValidUntil
  , lineStatus
  , isActiveLine
    -- * Changing a line
  , setWritten
  , setSignedShare
  , signByHand
  , clearSigned
  , markNotTakenUp
  , markReplaced
  , setFirmness
  , confirmFirm
  , refuseApiTermChange
  , setValidUntil
  , noSignReason
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Workbench.Money

-- | Lead sets the terms for an MRC; Follow takes the Lead's terms.
data LineRole
  = LeadLine
  | FollowLine
  deriving (Eq, Show)

-- | A firm quote can be signed. An indication cannot: it is not capacity.
data Firmness
  = FirmLine
  | IndicationOnly
  deriving (Eq, Show)

-- | Where a line stands. Bound is set when the MRC's Bound confirmation is
-- recorded (a later step); Declined and Replaced lines carry no share.
data LineStatus
  = StatusWritten
  | StatusSigned
  | StatusBound
  | StatusNotTakenUp
  | StatusDeclined
  | StatusReplaced
  deriving (Eq, Show)

-- | How a line arrived: keyed in by the broker, or returned by the insurer's
-- API (spec 5.14).
data LineChannel
  = ChannelTyped
  | ChannelApi
  deriving (Eq, Show)

-- | A commercial term of a line or its MRC that the insurer owns on an API
-- line. Brokerage and premium sit on the MRC, not on the line; they are named
-- here so a change to them can be refused for an API line by the same rule.
data LockedTerm
  = LockedWritten
  | LockedRole
  | LockedBrokerage
  | LockedPremium
  | LockedValidUntil
  deriving (Eq, Show)

-- | One market line. Fields are private; see the module header.
data Line = Line
  { lineStoredMarket :: Text
  , lineStoredRole :: LineRole
  , lineStoredWritten :: Percent
  , lineStoredSigned :: Percent
  , lineStoredSignedByHand :: Bool
  , lineStoredFirmness :: Firmness
  , lineStoredValidUntil :: Maybe Day
  , lineStoredStatus :: LineStatus
  , lineStoredChannel :: LineChannel
  , lineStoredFirmConfirmation :: Maybe Text
  -- ^ The note recorded when an indication went back to firm.
  }
  deriving (Eq, Show)

-- | Why a change to a line was refused.
data LineError
  = MarketNameMissing
  | WrittenMustBeMoreThanZero Percent
  | SignedAboveWritten Percent Percent
  -- ^ signed, written
  | WrittenBelowSigned Percent Percent
  -- ^ written, signed: decrease the signed share first
  | CannotSign NoSignReason
  | LineIsNotActive LineStatus
  | IndicationCannotBeSigned
  | ShareOutOfRange MoneyError
  | ApiTermsLocked LockedTerm
  -- ^ The insurer quoted this line by API and owns the term.
  | ApiFirmNeedsConfirmation
  -- ^ An API indication goes back to firm only with a confirmation note.
  | FirmConfirmationNeedsNote
  | LineIsAlreadyFirm
  deriving (Eq, Show)

-- | Why a line cannot be signed.
data NoSignReason
  = IsIndication
  | ValidityLapsed Day
  deriving (Eq, Show)

-- | A new line: a market, Lead or Follow, and the written share. It starts
-- firm, unsigned, with no validity date.
mkLine :: Text -> LineRole -> Percent -> Either LineError Line
mkLine market role written
  | T.null (T.strip market) = Left MarketNameMissing
  | percentPoints written <= 0 = Left (WrittenMustBeMoreThanZero written)
  | percentPoints written > 100 = Left (ShareOutOfRange (PercentOutOfRange (percentPoints written)))
  | otherwise =
      Right
        Line
          { lineStoredMarket = T.strip market
          , lineStoredRole = role
          , lineStoredWritten = written
          , lineStoredSigned = Percent 0
          , lineStoredSignedByHand = False
          , lineStoredFirmness = FirmLine
          , lineStoredValidUntil = Nothing
          , lineStoredStatus = StatusWritten
          , lineStoredChannel = ChannelTyped
          , lineStoredFirmConfirmation = Nothing
          }

-- | A line as the insurer's API returned it: firm by default, with the
-- date the quote stops being valid. Its terms are locked (see the module
-- header). The channel can only be set here, never by an edit.
mkApiLine :: Text -> LineRole -> Percent -> Day -> Either LineError Line
mkApiLine market role written validUntil = do
  line <- mkLine market role written
  Right line {lineStoredChannel = ChannelApi, lineStoredValidUntil = Just validUntil}

-- | The channel the line arrived by.
lineChannel :: Line -> LineChannel
lineChannel = lineStoredChannel

-- | The note recorded when the line went from indication back to firm.
lineFirmConfirmation :: Line -> Maybe Text
lineFirmConfirmation = lineStoredFirmConfirmation

-- | The insurer, by name.
lineMarket :: Line -> Text
lineMarket = lineStoredMarket

lineRole :: Line -> LineRole
lineRole = lineStoredRole

-- | What the market offered to take, as a share of the layer.
lineWritten :: Line -> Percent
lineWritten = lineStoredWritten

-- | What the market was finally given. Never more than written.
lineSigned :: Line -> Percent
lineSigned = lineStoredSigned

-- | True when the broker typed the signed share instead of pro-rata signing.
lineSignedByHand :: Line -> Bool
lineSignedByHand = lineStoredSignedByHand

lineFirmness :: Line -> Firmness
lineFirmness = lineStoredFirmness

-- | The date the quote stops being valid, if it has one.
lineValidUntil :: Line -> Maybe Day
lineValidUntil = lineStoredValidUntil

lineStatus :: Line -> LineStatus
lineStatus = lineStoredStatus

-- | A line whose shares can still change: written or signed. Bound, NTU,
-- declined and replaced lines are left alone here (a change to a Bound line
-- goes through the after-Final change process).
isActiveLine :: Line -> Bool
isActiveLine line =
  lineStatus line == StatusWritten || lineStatus line == StatusSigned

-- | Refuse a change to a line that is no longer active.
requireActive :: Line -> Either LineError ()
requireActive line =
  if isActiveLine line
    then Right ()
    else Left (LineIsNotActive (lineStatus line))

-- | Change the written share. It stays above zero and up to 100, and it
-- cannot go below the signed share: decrease the signed share first.
setWritten :: Percent -> Line -> Either LineError Line
setWritten written line = do
  refuseApiTermChange LockedWritten line
  requireActive line
  if percentPoints written <= 0
    then Left (WrittenMustBeMoreThanZero written)
    else
      if percentPoints written > 100
        then Left (ShareOutOfRange (PercentOutOfRange (percentPoints written)))
        else
          if written < lineSigned line
            then Left (WrittenBelowSigned written (lineSigned line))
            else Right line {lineStoredWritten = written}

-- | Record a signed share. This is the one place a signed share is stored,
-- so this is where /signed is never more than written/ is enforced. Zero is
-- always allowed. A share above zero is refused on an indication.
-- The flag says whether the broker typed the figure (kept as typed by
-- pro-rata signing) or pro-rata signing produced it.
setSignedShare :: Bool -> Percent -> Line -> Either LineError Line
setSignedShare byHand signed line = do
  requireActive line
  if percentPoints signed < 0 || percentPoints signed > 100
    then Left (ShareOutOfRange (PercentOutOfRange (percentPoints signed)))
    else
      if signed > lineWritten line
        then Left (SignedAboveWritten signed (lineWritten line))
        else
          if percentPoints signed > 0 && lineFirmness line == IndicationOnly
            then Left IndicationCannotBeSigned
            else
              Right
                line
                  { lineStoredSigned = signed
                  , lineStoredSignedByHand = byHand && percentPoints signed > 0
                  , lineStoredStatus = if percentPoints signed > 0 then StatusSigned else StatusWritten
                  }

-- | The broker types a signed share. It is kept exactly as typed when other
-- lines are signed pro rata. Refused above the written share, on an
-- indication, and on a quote whose validity has lapsed before the given day.
signByHand :: Day -> Percent -> Line -> Either LineError Line
signByHand today signed line =
  case noSignReason today line of
    Just reason | percentPoints signed > 0 -> Left (CannotSign reason)
    _ -> setSignedShare True signed line

-- | Remove the signed share (and the by-hand mark).
clearSigned :: Line -> Line
clearSigned line =
  if isActiveLine line
    then line {lineStoredSigned = Percent 0, lineStoredSignedByHand = False, lineStoredStatus = StatusWritten}
    else line

-- | A carrier that gets no firm order is marked NTU (not taken up). It keeps
-- its written share on record, but its signed share is cleared.
markNotTakenUp :: Line -> Line
markNotTakenUp line =
  line
    { lineStoredSigned = Percent 0
    , lineStoredSignedByHand = False
    , lineStoredStatus = StatusNotTakenUp
    }

-- | A carrier replaced after Final (spec 5.9). The line stays on record as
-- Replaced; it carries no share and is never on the Mudmap. The caller
-- records the date of the replacement on the change record.
markReplaced :: Line -> Line
markReplaced line =
  line
    { lineStoredSigned = Percent 0
    , lineStoredSignedByHand = False
    , lineStoredStatus = StatusReplaced
    }

-- | Mark a quote firm or an indication. A line that already has a signed
-- share cannot become an indication. An API line that is an indication goes
-- back to firm only through 'confirmFirm', which needs a note; a typed line
-- moves freely.
setFirmness :: Firmness -> Line -> Either LineError Line
setFirmness firmness line
  | firmness == IndicationOnly && percentPoints (lineSigned line) > 0 = Left IndicationCannotBeSigned
  | firmness == FirmLine && lineChannel line == ChannelApi && lineFirmness line == IndicationOnly = Left ApiFirmNeedsConfirmation
  | otherwise = Right line {lineStoredFirmness = firmness}

-- | Take an indication back to firm, recording who-said-so as a note (spec
-- 5.14.5: the broker confirms the insurer's agreement was received). The note
-- must say something once trimmed. Refused on a line that is already firm.
-- The terms of an API line stay locked.
confirmFirm :: Text -> Line -> Either LineError Line
confirmFirm note line
  | T.null (T.strip note) = Left FirmConfirmationNeedsNote
  | lineFirmness line == FirmLine = Left LineIsAlreadyFirm
  | otherwise =
      Right line {lineStoredFirmness = FirmLine, lineStoredFirmConfirmation = Just (T.strip note)}

-- | Refuse a change to a commercial term when the line came by API. A typed
-- line passes. Used by the line functions that change a term, and by whatever
-- changes the MRC's brokerage or premium on behalf of a line.
refuseApiTermChange :: LockedTerm -> Line -> Either LineError ()
refuseApiTermChange term line =
  case lineChannel line of
    ChannelApi -> Left (ApiTermsLocked term)
    ChannelTyped -> Right ()

-- | Set or clear the date the quote stops being valid. Locked on an API line:
-- a new date comes only from the insurer's new reply.
setValidUntil :: Maybe Day -> Line -> Either LineError Line
setValidUntil validUntil line = do
  refuseApiTermChange LockedValidUntil line
  Right line {lineStoredValidUntil = validUntil}

-- | Why this line cannot be signed today, if it cannot: it is an indication,
-- or its validity date is before today. (A quote valid until today can still
-- be signed today.)
noSignReason :: Day -> Line -> Maybe NoSignReason
noSignReason today line =
  case (lineFirmness line, lineValidUntil line) of
    (IndicationOnly, _) -> Just IsIndication
    (_, Just validUntil) | validUntil < today -> Just (ValidityLapsed validUntil)
    _ -> Nothing
