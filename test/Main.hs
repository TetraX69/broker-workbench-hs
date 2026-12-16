-- | Runs every specification for the Broker Workbench engine.
module Main (main) where

import qualified CurrencySpec
import qualified IdentifiersSpec
import qualified LayerSpec
import qualified LineSpec
import qualified MoneySpec
import qualified PlacementGoldenSpec
import qualified PricingSpec
import qualified SigningSpec
import qualified Sov.ImportSpec
import qualified Sov.TivSpec
import Test.Hspec (hspec)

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
