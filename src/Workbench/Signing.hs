{-# LANGUAGE OverloadedStrings #-}

-- | Signing the lines of one MRC down to the order.
--
-- Insurance view: carriers write more than 100% between them (over-placement
-- is normal). When the broker gets a firm order, say 100% of the layer, each
-- carrier is signed down in proportion to what it wrote. Rules:
--
-- * A carrier is never signed for more than it wrote.
-- * A share the broker typed by hand stays as typed; the other carriers
--   share what is left.
-- * Signed shares are worked to four decimal places. If rounding leaves the
--   total a hair away from the order, the largest line that has room takes
--   the difference.
-- * An indication, or a quote past its validity date, is not capacity: it is
--   never signed and does not count towards capacity secured.
-- * The workbench never changes the order. If the order is more than the
--   capacity secured, the broker must change the order.
--
-- All arithmetic is exact (fractions, then one rounding to four places).
module Workbench.Signing
  ( -- * The order
    mkOrder
  , SigningError (..)
    -- * Totals on one MRC
  , writtenTotal
  , signedTotal
  , capacitySecured
  , indicationTotal
    -- * Signing
  , signProRata
  , clearAllSigned
    -- * Is the MRC signed to its order?
  , OrderCheck (..)
  , checkSignedToOrder
  ) where

import Data.List (sortBy)
import Data.Ord (Down (..), comparing)
import Data.Scientific (Scientific)
import Data.Time (Day)
import Workbench.Line
import Workbench.Money

-- | Why signing was refused.
data SigningError
  = OrderOutOfRange Scientific
  -- ^ An order is more than 0 and at most 100.
  | LineRefused LineError
  deriving (Eq, Show)

-- | The order the broker has been given for an MRC, in percent points: more
-- than zero and no more than 100.
mkOrder :: Scientific -> Either SigningError Percent
mkOrder points
  | points <= 0 = Left (OrderOutOfRange points)
  | points > 100 = Left (OrderOutOfRange points)
  | otherwise = Right (Percent points)

-- | Everything the carriers wrote on the MRC. Can be above 100 (over-placed).
-- Lines that are NTU, declined or replaced do not count.
writtenTotal :: [Line] -> Percent
writtenTotal marketLines = sumPercent [lineWritten line | line <- marketLines, countsAsOffered line]

-- | Everything signed on the MRC.
signedTotal :: [Line] -> Percent
signedTotal marketLines = sumPercent [lineSigned line | line <- marketLines, countsAsOffered line]

-- | Lines that still stand as offers: written, signed or bound.
countsAsOffered :: Line -> Bool
countsAsOffered line =
  case lineStatus line of
    StatusWritten -> True
    StatusSigned -> True
    StatusBound -> True
    _ -> False

-- | What the carriers have firmly offered: the written shares of firm quotes
-- that are still valid today. An order cannot go above this.
capacitySecured :: Day -> [Line] -> Percent
capacitySecured today marketLines =
  sumPercent [lineWritten line | line <- marketLines, countsAsOffered line, noSignReason today line == Nothing]

-- | Written shares that are only indications or have lapsed. Shown to the
-- broker so they can see how much more would be available if confirmed firm.
indicationTotal :: Day -> [Line] -> Percent
indicationTotal today marketLines =
  sumPercent [lineWritten line | line <- marketLines, countsAsOffered line, noSignReason today line /= Nothing]

-- | Take away every signed share (the "Clear" button).
clearAllSigned :: [Line] -> [Line]
clearAllSigned = map clearSigned

-- | Sign pro rata to the order.
--
-- 1. A line that cannot be signed today (indication, lapsed) is set to zero.
-- 2. Shares the broker typed by hand stay as typed: their total is "fixed".
-- 3. What is left of the order, after the fixed shares, is shared between
--    the other signable lines in proportion to what they wrote, never more
--    than they wrote.
-- 4. Each share is rounded to four places; the largest line with room takes
--    any rounding difference so the total equals the order (or everything
--    written, if that is less).
--
-- Lines that are bound, NTU, declined or replaced are left as they are.
signProRata :: Day -> Percent -> [Line] -> Either SigningError [Line]
signProRata today order marketLines =
  case mapM applyPlan (zip marketLines plans) of
    Left problem -> Left (LineRefused problem)
    Right updated -> Right updated
  where
    plans :: [Plan]
    plans = planShares today order marketLines

    applyPlan :: (Line, Plan) -> Either LineError Line
    applyPlan (line, plan) =
      case plan of
        LeaveAlone -> Right line
        SetUnsigned -> setSignedShare False (Percent 0) line
        KeepByHand -> Right line
        SignAt share -> setSignedShare False share line

-- | What pro-rata signing does with one line.
data Plan
  = LeaveAlone
  | SetUnsigned
  | KeepByHand
  | SignAt Percent

-- | A signable line that is not fixed by hand, with its position in the list.
data Candidate = Candidate
  { candidatePosition :: Int
  , candidateWritten :: Rational
  }

planShares :: Day -> Percent -> [Line] -> [Plan]
planShares today order marketLines = [planFor position line | (position, line) <- zip [0 ..] marketLines]
  where
    orderPoints :: Rational
    orderPoints = toRational (percentPoints order)

    isSignable :: Line -> Bool
    isSignable line = isActiveLine line && noSignReason today line == Nothing

    isFixedByHand :: Line -> Bool
    isFixedByHand line = isSignable line && lineSignedByHand line

    fixedTotal :: Rational
    fixedTotal = sum [toRational (percentPoints (lineSigned line)) | line <- marketLines, isFixedByHand line]

    candidates :: [Candidate]
    candidates =
      [ Candidate position (toRational (percentPoints (lineWritten line)))
      | (position, line) <- zip [0 ..] marketLines
      , isSignable line
      , not (lineSignedByHand line)
      ]

    writtenByCandidates :: Rational
    writtenByCandidates = sum (map candidateWritten candidates)

    remainder :: Rational
    remainder = max 0 (orderPoints - fixedTotal)

    scale :: Rational
    scale = if writtenByCandidates > 0 then min 1 (remainder / writtenByCandidates) else 0

    firstShares :: [(Int, Percent)]
    firstShares =
      [(candidatePosition c, roundPercentToFourPlaces (candidateWritten c * scale)) | c <- candidates]

    -- How far the rounded shares are from where they should be.
    difference :: Percent
    difference =
      let target = min orderPoints (fixedTotal + writtenByCandidates)
          total = fixedTotal + sum [toRational (percentPoints share) | (_, share) <- firstShares]
       in roundPercentToFourPlaces (target - total)

    -- The largest written line that can take the difference without going
    -- below zero or above what it wrote. Ties go to the earlier line.
    lineToAdjust :: Maybe Int
    lineToAdjust =
      case sortBy (comparing (Down . candidateWritten)) (filter hasRoom candidates) of
        (best : _) -> Just (candidatePosition best)
        [] -> Nothing

    hasRoom :: Candidate -> Bool
    hasRoom candidate =
      case lookup (candidatePosition candidate) firstShares of
        Just share ->
          let moved = percentPoints share + percentPoints difference
           in moved >= 0 && toRational moved <= candidateWritten candidate
        Nothing -> False

    finalShares :: [(Int, Percent)]
    finalShares =
      if percentPoints difference == 0
        then firstShares
        else
          [ (position, if Just position == lineToAdjust then Percent (percentPoints share + percentPoints difference) else share)
          | (position, share) <- firstShares
          ]

    planFor :: Int -> Line -> Plan
    planFor position line
      | not (isActiveLine line) = LeaveAlone
      | not (isSignable line) = SetUnsigned
      | isFixedByHand line = KeepByHand
      | otherwise =
          case lookup position finalShares of
            Just share -> SignAt share
            Nothing -> SetUnsigned

-- | Is the MRC signed to its order?
data OrderCheck
  = SignedToOrder
  | NotSignedToOrder Percent
  -- ^ The signed total, which is not equal to the order.
  | OrderAboveCapacity Percent Percent
  -- ^ Capacity secured, and the indication-only shares that do not count.
  deriving (Eq, Show)

-- | The check that stands behind "Mark grid Final" for one MRC. The order
-- must not be above the capacity secured, and the signed total must equal
-- the order (to within 0.0001 of a percent point).
checkSignedToOrder :: Day -> Percent -> [Line] -> OrderCheck
checkSignedToOrder today order marketLines
  | percentPoints order > percentPoints capacity + tolerance = OrderAboveCapacity capacity (indicationTotal today marketLines)
  | abs (percentPoints (signedTotal marketLines) - percentPoints order) > tolerance = NotSignedToOrder (signedTotal marketLines)
  | otherwise = SignedToOrder
  where
    capacity :: Percent
    capacity = capacitySecured today marketLines

    tolerance :: Scientific
    tolerance = 0.0001
