module Main where

import qualified GHCExactPrintSpec
import qualified GoldenSpec
import Test.Hspec (describe, hspec)

main :: IO ()
main = hspec $ do
  describe "GHCExactPrint" GHCExactPrintSpec.spec
  describe "simpleBuilder" GoldenSpec.spec
