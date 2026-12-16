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
-- the broker's earnings.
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
  , FeePayee (..)
  , feePayeeLabel
  , QuoteFee
  , quoteFeeName
  , quoteFeeAmount
  , quoteFeeTaxable
  , quoteFeePayee
  , mkQuoteFee
  , TaxTreatment (..)
  , QuoteInput (..)
  , mkQuoteInput
    -- * What comes out
  , MarketShare (..)
  , QuoteSummary (..)
  , buildQuote
  , quoteReconciles
    -- * Errors
  , QuoteError (..)
  ) where

import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Money
import Workbench.Pricing
import Workbench.Tax

-- | One MRC as placed, with the currency it is in.
data QuoteMrc = QuoteMrc
  { quoteMrcId :: MrcId
  , quoteMrcCurrency :: Currency
  , quoteMrcPlacement :: MrcPlacement
  }
  deriving (Eq, Show)

-- | Who a fee is payable to.
data FeePayee
  = PayeeBroker
  | PayeeCarrier
  | PayeeMga
  deriving (Eq, Show)

-- | The word used on an invoice.
feePayeeLabel :: FeePayee -> Text
feePayeeLabel payee =
  case payee of
    PayeeBroker -> "Broker"
    PayeeCarrier -> "Carrier"
    PayeeMga -> "MGA"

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
-- payable to. It needs a name and an amount that is not negative.
mkQuoteFee :: Text -> Money -> Bool -> FeePayee -> Either QuoteError QuoteFee
mkQuoteFee name amount taxable payee
  | T.null (T.strip name) = Left QuoteFeeNameMissing
  | amount < zeroMoney = Left (QuoteFeeCannotBeNegative name amount)
  | otherwise = Right (QuoteFee (T.strip name) (roundToCents amount) taxable payee)

-- | Whether surplus lines tax applies.
data TaxTreatment
  = SurplusLinesTaxed TaxTable PlacementTaxState
  -- ^ A non-admitted placement: tax and stamping fees by the state of filing.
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

-- | The whole quote.
data QuoteSummary = QuoteSummary
  { quoteCurrency :: Currency
  , quoteMrcPremiums :: [(MrcId, Money)]
  -- ^ Premium placed on each MRC.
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
      remuneration = quoteInputRemuneration input
      brokerEarnings = earnings remuneration brokerage
      feeOnAccount = remunerationFeeCharged remuneration
      brokerFeeInTaxBase = if quoteInputBrokerFeeTaxable input then feeOnAccount else zeroMoney
      taxableFees = addMoney (sumMoney [quoteFeeAmount fee | fee <- fees, quoteFeeTaxable fee]) brokerFeeInTaxBase
      keptFromMarkets = subtractMoney brokerEarnings feeOnAccount
      netPremium = subtractMoney grossPremium keptFromMarkets
  statement <- taxStatementFor (quoteInputTaxTreatment input) grossPremium taxableFees
  let totalTaxes = maybe zeroMoney taxStatementTotal statement
  Right
    QuoteSummary
      { quoteCurrency = currency
      , quoteMrcPremiums = [(quoteMrcId mrc, mrcPlacementPremiumPlaced (quoteMrcPlacement mrc)) | mrc <- quoteInputMrcs input]
      , quoteGrossPlacedPremium = grossPremium
      , quoteFees = fees
      , quoteTotalFees = totalFees
      , quoteFeesToBroker = feesTo PayeeBroker
      , quoteFeesToCarriers = feesTo PayeeCarrier
      , quoteFeesToMga = feesTo PayeeMga
      , quoteTaxableFees = taxableFees
      , quoteTaxStatement = statement
      , quoteTotalTaxes = totalTaxes
      , quoteRemunerationFee = feeOnAccount
      , quoteGrossTotalPayable = sumMoney [grossPremium, totalFees, totalTaxes, feeOnAccount]
      , quoteBrokerage = brokerage
      , quoteBrokerEarnings = brokerEarnings
      , quoteNetPremiumToMarkets = netPremium
      , quoteNetPayableToMarkets = addMoney netPremium (feesTo PayeeCarrier)
      , quoteNetPayableToMga = feesTo PayeeMga
      , quoteMarketShares = marketSharesOf placements
      }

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
    SurplusLinesTaxed table placementState ->
      case calculateTaxes table placementState grossPremium taxableFees of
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

-- | Why a quote could not be built.
data QuoteError
  = QuoteHasNoMrcs
  | QuoteMixedCurrencies [Currency]
  | QuoteFeeNameMissing
  | QuoteFeeCannotBeNegative Text Money
  | QuoteTaxProblem TaxError
  deriving (Eq, Show)
