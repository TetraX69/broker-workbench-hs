-- | Runs every specification for the Broker Workbench engine.
module Main (main) where

import qualified CurrencySpec
import qualified IdentifiersSpec
import qualified MoneySpec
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
