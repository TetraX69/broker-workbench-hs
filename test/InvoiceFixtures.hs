{-# LANGUAGE OverloadedStrings #-}

-- | The placement and quotes the invoice tests share.
--
-- > M01  premium 1,000,000  brokerage 10%   Lead Syndicate 60%, Follow Co 40%
-- > M02  premium   500,000  brokerage 20%   Solo Insurer 100%
--
-- A Florida brokerage quote with a 5,000 broker policy fee (taxable), a
-- 2,000 inspection fee for Follow Co (not taxable) and a 3,000 MGA fee
-- (taxable): taxes are worked on 1,508,000, so 74,495.20 and 904.80.
module InvoiceFixtures
  ( usd
  , standardMrcs
  , mixedFees
  , floridaTreatment
  , headerFor
  , quoteWith
  , inputFor
  ) where

import Data.Text (Text)
import Data.Time (fromGregorian)
import TestHelpers (unwrap)
import Workbench.Currency
import Workbench.Identifiers
import Workbench.Line
import Workbench.Money
import Workbench.Pricing
import Workbench.QuoteTotal
import Workbench.Render.Invoice
import Workbench.Tax

usd :: Integer -> Money
usd amount = Money (fromInteger amount)

placed :: Integer -> Integer -> [(Text, Integer)] -> MrcPlacement
placed premium brokerage shares =
  let terms = unwrap (mkMrcTerms (usd premium) (Percent (fromInteger brokerage)))
      line (market, share) =
        let written = Percent (fromInteger share)
         in unwrap (setSignedShare False written (unwrap (mkLine market LeadLine written)))
   in placeMrc terms (map line shares)

standardMrcs :: Currency -> [QuoteMrc]
standardMrcs currency =
  [ QuoteMrc (MrcId "SC-000036-P01-M01") currency (placed 1000000 10 [("Lead Syndicate", 60), ("Follow Co", 40)])
  , QuoteMrc (MrcId "SC-000036-P01-M02") currency (placed 500000 20 [("Solo Insurer", 100)])
  ]

mixedFees :: [QuoteFee]
mixedFees =
  [ unwrap (mkQuoteFee "Policy fee" (usd 5000) True PayeeBroker)
  , unwrap (mkQuoteFee "Inspection fee" (usd 2000) False (PayeeCarrierMarket "Follow Co"))
  , unwrap (mkQuoteFee "MGA fee" (usd 3000) True PayeeMga)
  ]

floridaTreatment :: TaxTreatment
floridaTreatment = SurplusLinesTaxed defaultTaxTable (PlacementTaxState (unwrap (mkStateCode "FL")) Nothing) (fromGregorian 2026 1 1)

headerFor :: Text -> Remuneration -> PlacementHeader
headerFor insured remuneration =
  unwrap
    ( mkPlacementHeader
        (ClientId "SC-000036")
        (PlacementId "SC-000036-P01")
        insured
        (fromGregorian 2026 1 1)
        (fromGregorian 2026 12 31)
        remuneration
    )

quoteWith :: Currency -> Remuneration -> [QuoteFee] -> TaxTreatment -> QuoteSummary
quoteWith currency remuneration fees treatment =
  unwrap (buildQuote (mkQuoteInput (standardMrcs currency) fees remuneration treatment))

-- | An invoice input: insured name, quote, and whether the internal part shows.
inputFor :: Text -> Remuneration -> QuoteSummary -> Bool -> InvoiceInput
inputFor insured remuneration summary internal =
  InvoiceInput
    { invoiceInputHeader = headerFor insured remuneration
    , invoiceInputQuote = summary
    , invoiceInputRenewal = Nothing
    , invoiceInputIncludeInternalRemittance = internal
    }
