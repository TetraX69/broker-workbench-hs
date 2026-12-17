{-# LANGUAGE OverloadedStrings #-}

-- | The quote total: premium, fees, taxes, commission and who gets what.
--
-- Insurance view: a placed quote shows the insured one number to pay and the
-- broker a breakdown of where it goes. The pieces are kept apart, because
-- they are different things with different bases:
--
-- > Gross placed premium        what the carriers' lines add up to (Workbench.Pricing)
-- > + Fees                      each one marked taxable or not, and by who it is payable to
-- > + Surplus lines taxes and   itemised, worked on the premium and the taxable fees,
-- >   stamping fees             never folded into premium (Workbench.Tax)
-- > + Broker fee                only on a Fee account: the fee charged in place of brokerage
-- > = Gross total payable by the insured
--
-- and where that money goes:
--
-- > Net payable to markets      gross placed premium less the brokerage kept back,
-- >                             plus fees payable to carriers
-- > Payable to the MGA          fees payable to the MGA
-- > Taxes and stamping fees     remitted to the state of filing
-- > Fees retained by the broker fees payable to the broker
-- > Broker earnings             brokerage, capped brokerage, or the fee
-- > Sum of the five  =  Gross total payable   (always)
--
-- A fee is payable to the broker, to a carrier or to an MGA ('FeePayee').
-- A carrier or MGA policy or inspection fee goes to them. It never counts as
-- the broker's earnings. A carrier fee can name the market it belongs to
-- ('PayeeCarrierMarket', matched without regard to case); it then goes into
-- that market's net payable. A
-- carrier fee that names nobody ('PayeeCarrier') stays in an unattributed
-- pool that is still part of the total paid to markets.
--
-- Each market's net payable ('CarrierNet') is worked as:
--
-- > net premium  = its gross share of premium - the brokerage kept back from it
-- > net payable  = net premium + carrier fees attributed to it
--
-- The brokerage kept back from a market is its own line brokerage on a
-- Brokerage account, nothing on a Fee account, and on a Capped account its
-- own brokerage while the total is within the cap. Over the cap, the cap is
-- shared out in proportion to each market's brokerage, to the cent, with
-- any odd cent going to the market with the most brokerage.
--
-- How the broker is paid ('Remuneration'):
--
-- * __Brokerage__: the brokerage is kept back from the premium paid to the
--   markets. The insured pays the gross premium.
-- * __Capped brokerage__: the same, but the broker keeps back no more than
--   the cap. The excess stays with the markets as part of their net.
-- * __Fee__: the markets are paid the whole premium, and the insured pays
--   the fee on top. Whether that fee is part of the tax base is an explicit
--   flag on the quote ('quoteInputBrokerFeeTaxable'), true unless set
--   otherwise, because most states include broker fees in the surplus lines
--   tax base.
--
-- Commission is worked on the premium before taxes and fees, exactly as
-- "Workbench.Pricing" does. This module adds no new rule to it.
--
-- Haskell view: 'buildQuote' is a pure function from a 'QuoteInput' to a
-- 'QuoteSummary' (or a 'QuoteError'). It calls 'calculateTaxes' and
-- 'earnings' rather than repeating their arithmetic.
module Workbench.QuoteTotal
  ( -- * What goes in
    QuoteMrc (..)
  , mkQuoteMrc
  , withMrcLayer
  , MrcLayerFigures (..)
  , FeePayee (..)
  , feePayeeLabel
  , QuoteFee
  , quoteFeeName
  , quoteFeeAmount
  , quoteFeeTaxable
  , quoteFeePayee
  , isCarrierPayee
  , mkQuoteFee
  , TaxTreatment (..)
  , QuoteInput (..)
  , mkQuoteInput
    -- * What comes out
  , MarketShare (..)
  , CarrierNet (..)
  , QuoteSummary (..)
  , buildQuote
  , quoteReconciles
    -- * Errors
  , QuoteError (..)
  ) where

import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Layer
import Workbench.Money
import Workbench.Pricing
import Workbench.Tax

-- | One MRC as placed, with the currency it is in.
data QuoteMrc = QuoteMrc
  { quoteMrcId :: MrcId
  , quoteMrcCurrency :: Currency
  , quoteMrcPlacement :: MrcPlacement
  , quoteMrcLayer :: Maybe Layer
  -- ^ The layer the MRC covers, when the quote should show its effective
  -- limit and rate on line. 'Nothing' leaves those figures out.
  }
  deriving (Eq, Show)

-- | An MRC with no layer attached: the quote shows its premium only.
mkQuoteMrc :: MrcId -> Currency -> MrcPlacement -> QuoteMrc
mkQuoteMrc mrcId currency placement = QuoteMrc mrcId currency placement Nothing

-- | Attach the layer an MRC covers, so the quote shows the limit the MRC
-- really participates in and its rate on line.
withMrcLayer :: Layer -> QuoteMrc -> QuoteMrc
withMrcLayer layer mrc = mrc {quoteMrcLayer = Just layer}

-- | The limit an MRC participates in and its rate on line.
--
-- Rate on line is the MRC's 100% premium over the effective limit, to four
-- places. A 20% Quota Share across 50,000,000 with a premium of 200,000 is
-- 200,000 over 10,000,000: 2.0000%, not 0.4000%.
data MrcLayerFigures = MrcLayerFigures
  { mrcFiguresMrc :: MrcId
  , mrcFiguresEffectiveLimit :: Maybe Money
  -- ^ 'Nothing' when no layer was given for the MRC.
  , mrcFiguresRateOnLine :: Maybe Percent
  -- ^ 'Nothing' when no layer was given or the effective limit is nil.
  }
  deriving (Eq, Show)

-- | Work out the limit and rate on line for one MRC.
mrcLayerFigures :: QuoteMrc -> MrcLayerFigures
mrcLayerFigures mrc =
  case quoteMrcLayer mrc of
    Nothing -> MrcLayerFigures (quoteMrcId mrc) Nothing Nothing
    Just layer ->
      MrcLayerFigures
        (quoteMrcId mrc)
        (Just (effectiveLayerLimit layer))
        (layerRateOnLine (mrcPlacementPremiumAtHundred (quoteMrcPlacement mrc)) layer)

-- | Who a fee is payable to.
data FeePayee
  = PayeeBroker
  | PayeeCarrier
  -- ^ A carrier fee that names no market: the unattributed pool.
  | PayeeCarrierMarket Text
  -- ^ A carrier fee that belongs to one named market.
  | PayeeMga
  deriving (Eq, Show)

-- | The word used on an invoice.
feePayeeLabel :: FeePayee -> Text
feePayeeLabel payee =
  case payee of
    PayeeBroker -> "Broker"
    PayeeCarrier -> "Carrier"
    PayeeCarrierMarket _ -> "Carrier"
    PayeeMga -> "MGA"

-- | Is the fee payable to a carrier, named or not?
isCarrierPayee :: FeePayee -> Bool
isCarrierPayee payee =
  case payee of
    PayeeCarrier -> True
    PayeeCarrierMarket _ -> True
    PayeeBroker -> False
    PayeeMga -> False

-- | A policy, inspection or broker fee charged to the insured. Built only
-- with 'mkQuoteFee'.
data QuoteFee = QuoteFee
  { quoteFeeStoredName :: Text
  , quoteFeeStoredAmount :: Money
  , quoteFeeStoredTaxable :: Bool
  , quoteFeeStoredPayee :: FeePayee
  }
  deriving (Eq, Show)

-- | The name shown on the invoice.
quoteFeeName :: QuoteFee -> Text
quoteFeeName = quoteFeeStoredName

-- | The amount, to the cent.
quoteFeeAmount :: QuoteFee -> Money
quoteFeeAmount = quoteFeeStoredAmount

-- | Is the fee part of the base the state taxes (on lines that tax fees)?
quoteFeeTaxable :: QuoteFee -> Bool
quoteFeeTaxable = quoteFeeStoredTaxable

-- | Who the fee is payable to.
quoteFeePayee :: QuoteFee -> FeePayee
quoteFeePayee = quoteFeeStoredPayee

-- | Build a fee: name, amount, whether it is in the tax base, and who it is
-- payable to. It needs a name and an amount that is not negative. A fee
-- payable to a named market needs that market's name.
mkQuoteFee :: Text -> Money -> Bool -> FeePayee -> Either QuoteError QuoteFee
mkQuoteFee name amount taxable payee
  | T.null (T.strip name) = Left QuoteFeeNameMissing
  | amount < zeroMoney = Left (QuoteFeeCannotBeNegative name amount)
  | otherwise = do
      tidyPayee <- tidyFeePayee (T.strip name) payee
      Right (QuoteFee (T.strip name) (roundToCents amount) taxable tidyPayee)

-- | Strip the market name on an attributed carrier fee and refuse a blank one.
tidyFeePayee :: Text -> FeePayee -> Either QuoteError FeePayee
tidyFeePayee feeName payee =
  case payee of
    PayeeCarrierMarket market ->
      if T.null (T.strip market)
        then Left (QuoteFeeMarketNameMissing feeName)
        else Right (PayeeCarrierMarket (T.strip market))
    _ -> Right payee

-- | Whether surplus lines tax applies.
data TaxTreatment
  = SurplusLinesTaxed TaxTable PlacementTaxState Day
  -- ^ A non-admitted placement: tax and stamping fees by the state of filing,
  -- on the schedule in force on the given day (the policy inception date).
  | NoSurplusLinesTax
  -- ^ An admitted placement: no surplus lines tax or stamping fee.

-- | Everything the quote is built from.
data QuoteInput = QuoteInput
  { quoteInputMrcs :: [QuoteMrc]
  , quoteInputFees :: [QuoteFee]
  , quoteInputRemuneration :: Remuneration
  , quoteInputTaxTreatment :: TaxTreatment
  , quoteInputBrokerFeeTaxable :: Bool
  -- ^ Only used on a Fee account: is the broker fee in the tax base?
  }

-- | A quote input with the broker fee taxable, which is the usual position
-- for US surplus lines. Set 'quoteInputBrokerFeeTaxable' to 'False' on the
-- result for a state that does not tax it.
mkQuoteInput :: [QuoteMrc] -> [QuoteFee] -> Remuneration -> TaxTreatment -> QuoteInput
mkQuoteInput mrcs fees remuneration treatment = QuoteInput mrcs fees remuneration treatment True

-- | What one market is due, over every MRC it has a line on.
data MarketShare = MarketShare
  { marketShareMarket :: Text
  , marketSharePremium :: Money
  -- ^ Its share of the gross placed premium.
  , marketShareBrokerage :: Money
  -- ^ Brokerage on that share, before any cap or fee rule.
  }
  deriving (Eq, Show)

-- | What one market is paid, after the brokerage kept back from it and with
-- any carrier fee attributed to it.
data CarrierNet = CarrierNet
  { carrierNetMarket :: Text
  , carrierNetGrossPremium :: Money
  -- ^ Its share of the gross placed premium.
  , carrierNetUncappedBrokerage :: Money
  -- ^ Brokerage on that share before any cap or fee rule.
  , carrierNetBrokerageKept :: Money
  -- ^ The brokerage actually kept back from it under the account's rule.
  , carrierNetPremium :: Money
  -- ^ Gross premium less the brokerage kept back.
  , carrierNetAttributedFees :: Money
  -- ^ Carrier fees that name this market.
  , carrierNetPayable :: Money
  -- ^ Net premium plus attributed fees: what this market is paid.
  }
  deriving (Eq, Show)

-- | The whole quote.
data QuoteSummary = QuoteSummary
  { quoteCurrency :: Currency
  , quoteMrcPremiums :: [(MrcId, Money)]
  -- ^ Premium placed on each MRC.
  , quoteMrcLayerFigures :: [MrcLayerFigures]
  -- ^ Effective limit and rate on line for each MRC, in the same order.
  , quoteGrossPlacedPremium :: Money
  , quoteFees :: [QuoteFee]
  , quoteTotalFees :: Money
  -- ^ Every fee line, whoever it is payable to.
  , quoteFeesToBroker :: Money
  , quoteFeesToCarriers :: Money
  , quoteFeesToMga :: Money
  , quoteTaxableFees :: Money
  -- ^ The fees in the tax base: taxable fee lines, and the broker fee on a Fee account if it is taxable.
  , quoteTaxStatement :: Maybe TaxStatement
  -- ^ Itemised taxes and stamping fees. 'Nothing' when no surplus lines tax applies.
  , quoteTotalTaxes :: Money
  , quoteRemunerationFee :: Money
  -- ^ The broker fee charged to the insured on a Fee account; nil otherwise.
  , quoteGrossTotalPayable :: Money
  -- ^ What the insured pays.
  , quoteBrokerage :: Money
  -- ^ Brokerage on the placement, before any cap or fee rule.
  , quoteBrokerEarnings :: Money
  -- ^ Brokerage, capped brokerage, or the fee, as the account is paid.
  , quoteNetPremiumToMarkets :: Money
  -- ^ Gross placed premium less the brokerage kept back.
  , quoteNetPayableToMarkets :: Money
  -- ^ The net premium plus any fees payable to carriers.
  , quoteNetPayableToMga :: Money
  -- ^ Fees payable to the MGA.
  , quoteMarketShares :: [MarketShare]
  , quoteCarrierNets :: [CarrierNet]
  -- ^ What each market is paid.
  , quoteUnattributedCarrierFees :: Money
  -- ^ Carrier fees that name no market. Part of the net payable to markets.
  }
  deriving (Eq, Show)

-- | Build the quote.
--
-- The checks: there is at least one MRC, and every MRC is in the same
-- currency (nothing is converted). The taxable fees go into the tax
-- calculation; the other fees do not.
buildQuote :: QuoteInput -> Either QuoteError QuoteSummary
buildQuote input = do
  currency <- singleCurrency (quoteInputMrcs input)
  let placements = map quoteMrcPlacement (quoteInputMrcs input)
      grossPremium = premiumPlaced placements
      brokerage = totalBrokerage placements
      fees = quoteInputFees input
      totalFees = sumMoney (map quoteFeeAmount fees)
      feesTo payee = sumMoney [quoteFeeAmount fee | fee <- fees, quoteFeePayee fee == payee]
      feesToCarriers = sumMoney [quoteFeeAmount fee | fee <- fees, isCarrierPayee (quoteFeePayee fee)]
      unattributedFees = feesTo PayeeCarrier
      remuneration = wholeCents (quoteInputRemuneration input)
      brokerEarnings = earnings remuneration brokerage
      feeOnAccount = remunerationFeeCharged remuneration
      brokerFeeInTaxBase = if quoteInputBrokerFeeTaxable input then feeOnAccount else zeroMoney
      taxableFees = addMoney (sumMoney [quoteFeeAmount fee | fee <- fees, quoteFeeTaxable fee]) brokerFeeInTaxBase
      keptFromMarkets = subtractMoney brokerEarnings feeOnAccount
      netPremium = subtractMoney grossPremium keptFromMarkets
  let marketShares = marketSharesOf placements
  checkFeeMarkets fees marketShares
  statement <- taxStatementFor (quoteInputTaxTreatment input) grossPremium taxableFees
  let totalTaxes = maybe zeroMoney taxStatementTotal statement
  Right
    QuoteSummary
      { quoteCurrency = currency
      , quoteMrcPremiums = [(quoteMrcId mrc, mrcPlacementPremiumPlaced (quoteMrcPlacement mrc)) | mrc <- quoteInputMrcs input]
      , quoteMrcLayerFigures = map mrcLayerFigures (quoteInputMrcs input)
      , quoteGrossPlacedPremium = grossPremium
      , quoteFees = fees
      , quoteTotalFees = totalFees
      , quoteFeesToBroker = feesTo PayeeBroker
      , quoteFeesToCarriers = feesToCarriers
      , quoteFeesToMga = feesTo PayeeMga
      , quoteTaxableFees = taxableFees
      , quoteTaxStatement = statement
      , quoteTotalTaxes = totalTaxes
      , quoteRemunerationFee = feeOnAccount
      , quoteGrossTotalPayable = sumMoney [grossPremium, totalFees, totalTaxes, feeOnAccount]
      , quoteBrokerage = brokerage
      , quoteBrokerEarnings = brokerEarnings
      , quoteNetPremiumToMarkets = netPremium
      , quoteNetPayableToMarkets = addMoney netPremium feesToCarriers
      , quoteNetPayableToMga = feesTo PayeeMga
      , quoteMarketShares = marketShares
      , quoteCarrierNets = carrierNetsOf remuneration marketShares fees
      , quoteUnattributedCarrierFees = unattributedFees
      }

-- | A cap or a fee is money, so it is held to the cent. This keeps the
-- brokerage shared out between markets equal to the broker's earnings.
wholeCents :: Remuneration -> Remuneration
wholeCents remuneration =
  case remuneration of
    RemunerationBrokerage -> RemunerationBrokerage
    RemunerationCapped cap -> RemunerationCapped (roundToCents cap)
    RemunerationFee fee -> RemunerationFee (roundToCents fee)

-- | Market names are matched without regard to case, so "Follow Co" and
-- "follow co" are the same market. Spaces at the ends are already stripped.
sameMarketName :: Text -> Text -> Bool
sameMarketName first second = T.toCaseFold first == T.toCaseFold second

-- | The market on the quote that a carrier fee belongs to, if any. If two
-- markets differ only by case, the fee goes to the first, so it is never
-- counted twice.
marketOfFee :: [MarketShare] -> QuoteFee -> Maybe Text
marketOfFee shares fee =
  case quoteFeePayee fee of
    PayeeCarrierMarket named ->
      case [marketShareMarket share | share <- shares, sameMarketName (marketShareMarket share) named] of
        (found : _) -> Just found
        [] -> Nothing
    _ -> Nothing

-- | Every fee that names a market must name one that is on the quote.
checkFeeMarkets :: [QuoteFee] -> [MarketShare] -> Either QuoteError ()
checkFeeMarkets fees shares =
  case [(quoteFeeName fee, market) | fee <- fees, PayeeCarrierMarket market <- [quoteFeePayee fee], marketOfFee shares fee == Nothing] of
    [] -> Right ()
    (feeName, market) : _ -> Left (QuoteFeeMarketNotOnQuote feeName market)

-- | What each market is paid. The brokerage kept back follows the account:
-- a Brokerage account keeps each market's own brokerage; a Fee account keeps
-- none; a Capped account keeps each market's own brokerage while the total
-- is within the cap, and otherwise shares the cap out in proportion to each
-- market's brokerage (cent-exact, odd cent to the largest).
carrierNetsOf :: Remuneration -> [MarketShare] -> [QuoteFee] -> [CarrierNet]
carrierNetsOf remuneration shares fees =
  [ CarrierNet
      { carrierNetMarket = marketShareMarket share
      , carrierNetGrossPremium = marketSharePremium share
      , carrierNetUncappedBrokerage = marketShareBrokerage share
      , carrierNetBrokerageKept = kept
      , carrierNetPremium = netPremium
      , carrierNetAttributedFees = attributed
      , carrierNetPayable = addMoney netPremium attributed
      }
  | (share, kept) <- zip shares keptAmounts
  , let netPremium = subtractMoney (marketSharePremium share) kept
  , let attributed =
          sumMoney
            [ quoteFeeAmount fee
            | fee <- fees
            , marketOfFee shares fee == Just (marketShareMarket share)
            ]
  ]
  where
    ownBrokerage :: [Money]
    ownBrokerage = map marketShareBrokerage shares

    keptAmounts :: [Money]
    keptAmounts =
      case remuneration of
        RemunerationBrokerage -> ownBrokerage
        RemunerationFee _ -> map (const zeroMoney) shares
        RemunerationCapped cap ->
          if sumMoney ownBrokerage <= cap
            then ownBrokerage
            else
              map
                snd
                ( splitMoney
                    cap
                    [(marketShareMarket share, Percent (moneyAmount (marketShareBrokerage share))) | share <- shares]
                )

-- | The currency every MRC shares, or the reason there is none.
singleCurrency :: [QuoteMrc] -> Either QuoteError Currency
singleCurrency mrcs =
  case nub (map quoteMrcCurrency mrcs) of
    [] -> Left QuoteHasNoMrcs
    [only] -> Right only
    several -> Left (QuoteMixedCurrencies several)

-- | The itemised taxes, if the placement is surplus lines.
taxStatementFor :: TaxTreatment -> Money -> Money -> Either QuoteError (Maybe TaxStatement)
taxStatementFor treatment grossPremium taxableFees =
  case treatment of
    NoSurplusLinesTax -> Right Nothing
    SurplusLinesTaxed table placementState applicableDate ->
      case calculateTaxes table placementState applicableDate grossPremium taxableFees of
        Left problem -> Left (QuoteTaxProblem problem)
        Right statement -> Right (Just statement)

-- | The fee the insured pays on a Fee account, in place of brokerage.
remunerationFeeCharged :: Remuneration -> Money
remunerationFeeCharged remuneration =
  case remuneration of
    RemunerationFee fee -> fee
    _ -> zeroMoney

-- | Each market's premium and brokerage, added up over every MRC it signs
-- on, in order of first appearance.
marketSharesOf :: [MrcPlacement] -> [MarketShare]
marketSharesOf placements =
  let shares = concatMap mrcPlacementLines placements
      markets = nub (map lineShareMarket shares)
   in [ MarketShare
          market
          (sumMoney [lineSharePremium share | share <- shares, lineShareMarket share == market])
          (sumMoney [lineShareBrokerage share | share <- shares, lineShareMarket share == market])
      | market <- markets
      ]

-- | Does the money add up? The gross total payable must equal the net to
-- markets, plus what is payable to the MGA, plus taxes, plus the fees the
-- broker retains, plus the broker's earnings. 'buildQuote'
-- always gives 'True'; this is here so a test, or a screen, can check it.
quoteReconciles :: QuoteSummary -> Bool
quoteReconciles summary =
  quoteGrossTotalPayable summary
    == sumMoney
      [ quoteNetPayableToMarkets summary
      , quoteNetPayableToMga summary
      , quoteTotalTaxes summary
      , quoteFeesToBroker summary
      , quoteBrokerEarnings summary
      ]
    && carrierNetsReconcile summary

-- | The per-market figures add up: what each market is paid, plus the carrier
-- fees that name nobody, is the net payable to markets, to the cent.
carrierNetsReconcile :: QuoteSummary -> Bool
carrierNetsReconcile summary =
  addMoney (sumMoney (map carrierNetPayable (quoteCarrierNets summary))) (quoteUnattributedCarrierFees summary)
    == quoteNetPayableToMarkets summary

-- | Why a quote could not be built.
data QuoteError
  = QuoteHasNoMrcs
  | QuoteMixedCurrencies [Currency]
  | QuoteFeeNameMissing
  | QuoteFeeCannotBeNegative Text Money
  | QuoteFeeMarketNameMissing Text
  -- ^ A fee payable to a named market, but no market name was given (fee name).
  | QuoteFeeMarketNotOnQuote Text Text
  -- ^ Fee name, then the market it names, which has no signed line on the quote.
  | QuoteTaxProblem TaxError
  deriving (Eq, Show)
