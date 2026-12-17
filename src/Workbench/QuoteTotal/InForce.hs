{-# LANGUAGE OverloadedStrings #-}

-- | A quote built from the MRCs as they stand in force.
--
-- Insurance view: after a mid-term endorsement (a new limit, a new slice
-- share, an additional or return premium) the broker should not have to
-- re-key the MRC to see what the quote and invoice now say. This module takes
-- each MRC /in force/ (the bound record plus every Agreed endorsement, see
-- "Workbench.PostBind.InForce") and builds the quote from it:
--
-- * the premium is the premium in force, and brokerage is the earnings in
--   force, before any Fee or Capped Brokerage rule (the quote applies that);
-- * each carrier's share is the premium in force split pro rata to the lines
--   still bound, to the cent, with any odd cent going to the largest line;
-- * the layer is the layer in force: its type (which the in-force record
--   does not hold, so the caller says it), and the band limit, attachment and
--   slice share in force. The quote then shows the effective limit and rate on
--   line worked from those, so a limit or slice-share endorsement flows
--   straight through to the quote and invoice.
--
-- The in-force record is the only source: nothing is typed in again.
module Workbench.QuoteTotal.InForce
  ( QuoteInForceError (..)
  , premiumAtHundredInForce
  , quoteMrcFromInForce
  , buildQuoteFromInForce
  ) where

import Data.List (sortOn)
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Money
import Workbench.PostBind.InForce
import Workbench.Pricing
import Workbench.QuoteTotal

-- | Why a quote could not be built from the MRCs in force.
data QuoteInForceError
  = InForceLayerRefused MrcId LayerError
  -- ^ The limit, attachment or slice share in force does not make a valid
  -- layer of its type (for example a Quota Share endorsed to attach above nil).
  | NoLinesInForce MrcId
  -- ^ The MRC has no bound line in force (it is cancelled, or every carrier
  -- has left), so there is nothing to quote.
  | InForceQuoteRefused QuoteError
  -- ^ The quote itself was refused: no MRCs, mixed currencies, a bad fee.
  deriving (Eq, Show)

-- | The MRC's 100% premium in force. With no endorsement premium it is the
-- figure of record as bound, untouched. Once endorsement premium has moved
-- the premium, it is worked back from the premium in force and the total
-- signed share, to the cent (premium placed is the 100% premium times the
-- signed share, so the 100% premium is the premium placed over the share).
premiumAtHundredInForce :: MrcInForce -> Money
premiumAtHundredInForce mrc
  | inForceEndorsementPremium mrc == zeroMoney = inForcePremiumAtHundredAsBound mrc
  | percentPoints (inForceTotalShare mrc) <= 0 = inForcePremiumAtHundredAsBound mrc
  | otherwise =
      roundRationalToCents
        (toRational (moneyAmount (inForcePremium mrc)) * 100 / toRational (percentPoints (inForceTotalShare mrc)))

-- | Spread an amount over lines pro rata to their shares, to the cent. Each
-- part is rounded half away from zero; the odd cent that rounding leaves
-- (or takes) goes to the largest share, the earliest on a tie, so the parts
-- add up to the amount exactly.
spreadByShare :: Money -> [Percent] -> [Money]
spreadByShare amount shares =
  let total = sum (map (toRational . percentPoints) shares)
      part share = roundRationalToCents (toRational (moneyAmount amount) * toRational (percentPoints share) / total)
      parts = map part shares
      leftover = subtractMoney amount (sumMoney parts)
      largest = largestIndex shares
   in [if index == largest then addMoney money leftover else money | (index, money) <- zip [0 :: Int ..] parts]

-- | The position of the largest share; the earliest if there is a tie.
largestIndex :: [Percent] -> Int
largestIndex shares =
  case sortOn (\(index, share) -> (negate (percentPoints share), index)) (zip [0 :: Int ..] shares) of
    ((index, _) : _) -> index
    [] -> 0

-- | The MRC priced as it stands in force: the premium in force and the
-- earnings in force, shared out over the lines still bound.
placementInForce :: MrcInForce -> Either QuoteInForceError MrcPlacement
placementInForce mrc =
  let bound = [line | line <- inForceLines mrc, lineInForceStanding line == LineBound]
      shares = map lineInForceShare bound
   in if null bound
        then Left (NoLinesInForce (inForceMrc mrc))
        else
          Right
            MrcPlacement
              { mrcPlacementPremiumAtHundred = premiumAtHundredInForce mrc
              , mrcPlacementSignedTotal = inForceTotalShare mrc
              , mrcPlacementPremiumPlaced = inForcePremium mrc
              , mrcPlacementBrokerage = inForceEarnings mrc
              , mrcPlacementLines =
                  [ LineShare (lineInForceMarket line) share premium brokerage
                  | (line, share, premium, brokerage) <-
                      zip4' bound shares (spreadByShare (inForcePremium mrc) shares) (spreadByShare (inForceEarnings mrc) shares)
                  ]
              }

-- | Four lists side by side, as far as the shortest.
zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

-- | One MRC in force as a quote line, with its layer in force. The caller
-- gives the layer type: the in-force record keeps the limit, attachment and
-- slice share, not the type.
quoteMrcFromInForce :: LayerType -> MrcInForce -> Either QuoteInForceError QuoteMrc
quoteMrcFromInForce kind mrc = do
  placed <- placementInForce mrc
  layer <-
    case mkLayer kind (inForceLimit mrc) (inForceAttachment mrc) of
      Left problem -> Left (InForceLayerRefused (inForceMrc mrc) problem)
      Right made ->
        case setLayerSliceShare (inForceSliceShare mrc) made of
          Left problem -> Left (InForceLayerRefused (inForceMrc mrc) problem)
          Right sliced -> Right sliced
  Right (withMrcLayer layer (mkQuoteMrc (inForceMrc mrc) (inForceCurrency mrc) placed))

-- | The quote for the MRCs as they stand in force. Everything the quote says
-- about each MRC (premium, brokerage, carrier shares, effective limit, rate
-- on line) comes from the in-force record. Fees, the remuneration basis and
-- the tax treatment are the quote's own, as in 'buildQuote'.
buildQuoteFromInForce ::
  [(LayerType, MrcInForce)] ->
  [QuoteFee] ->
  Remuneration ->
  TaxTreatment ->
  Either QuoteInForceError QuoteSummary
buildQuoteFromInForce mrcs fees remuneration treatment = do
  quoteMrcs <- mapM (\(kind, mrc) -> quoteMrcFromInForce kind mrc) mrcs
  case buildQuote (mkQuoteInput quoteMrcs fees remuneration treatment) of
    Left problem -> Left (InForceQuoteRefused problem)
    Right summary -> Right summary
