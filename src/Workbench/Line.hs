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
module Workbench.Line
  ( -- * Lines
    LineRole (..)
  , Firmness (..)
  , LineStatus (..)
  , Line
  , LineError (..)
  , NoSignReason (..)
    -- * Building and reading
  , mkLine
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
          }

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
-- share cannot become an indication.
setFirmness :: Firmness -> Line -> Either LineError Line
setFirmness firmness line =
  if firmness == IndicationOnly && percentPoints (lineSigned line) > 0
    then Left IndicationCannotBeSigned
    else Right line {lineStoredFirmness = firmness}

-- | Set or clear the date the quote stops being valid.
setValidUntil :: Maybe Day -> Line -> Line
setValidUntil validUntil line = line {lineStoredValidUntil = validUntil}

-- | Why this line cannot be signed today, if it cannot: it is an indication,
-- or its validity date is before today. (A quote valid until today can still
-- be signed today.)
noSignReason :: Day -> Line -> Maybe NoSignReason
noSignReason today line =
  case (lineFirmness line, lineValidUntil line) of
    (IndicationOnly, _) -> Just IsIndication
    (_, Just validUntil) | validUntil < today -> Just (ValidityLapsed validUntil)
    _ -> Nothing
