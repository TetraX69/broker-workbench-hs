-- | Runs every specification for the Broker Workbench engine.
module Main (main) where

import qualified CurrencySpec
import qualified IdentifiersSpec
import qualified LayerSpec
import qualified LineSpec
import qualified MoneySpec
import qualified PermissionsSpec
import qualified PlacementGoldenSpec
import qualified PricingSpec
import qualified SanctionsSpec
import qualified SigningSpec
import qualified Sov.ImportSpec
import qualified Sov.TivSpec
import Test.Hspec (hspec)
import qualified GatesSpec
import qualified InForceSpec
import qualified DeductibleSpec
import qualified PerilSpec
import qualified PostBindSpec
import qualified QuoteTotalSpec
import qualified ClaimRecoverySpec
import qualified MultiPerilSpec
import qualified ChangeAfterFinalSpec
import qualified RenewalSpec
import qualified CarrierNetSpec
import qualified PolicyAggregateSpec
import qualified InvoiceSpec
import qualified TaxSpec
import qualified ClearFlagSpec
import qualified HybridTowerSpec
import qualified SlicePricingSpec
import qualified SliceEndorsementSpec
import qualified QuoteRolSpec
import qualified ApiLinesSpec
import qualified InsurerReplySpec
import qualified QuoteInForceSpec
import qualified ApiSpec
import qualified ValidationSpec

main :: IO ()
main = do
  hspec $ do
    MoneySpec.spec
    CurrencySpec.spec
    IdentifiersSpec.spec
    Sov.TivSpec.spec
    Sov.ImportSpec.spec
    LayerSpec.spec
    LineSpec.spec
    SigningSpec.spec
    PricingSpec.spec
    PlacementGoldenSpec.spec
    PermissionsSpec.spec
    SanctionsSpec.spec
    GatesSpec.spec
    ValidationSpec.spec
    PostBindSpec.spec
    InForceSpec.spec
    PerilSpec.spec
    DeductibleSpec.spec
    TaxSpec.spec
    ClearFlagSpec.spec
    HybridTowerSpec.spec
    SlicePricingSpec.spec
    SliceEndorsementSpec.spec
    QuoteRolSpec.spec
    ApiLinesSpec.spec
    InsurerReplySpec.spec
    QuoteInForceSpec.spec
    ApiSpec.spec
    QuoteTotalSpec.spec
    ClaimRecoverySpec.spec
    MultiPerilSpec.spec
    ChangeAfterFinalSpec.spec
    RenewalSpec.spec
    CarrierNetSpec.spec
    PolicyAggregateSpec.spec
    InvoiceSpec.spec
