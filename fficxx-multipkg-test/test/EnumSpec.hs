module EnumSpec (spec) where

import EnumTest (color_code)
import EnumTest.Enum (Color (..), Level (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec =
  describe "enum" $ do
    it "should have the values defined in the C++ header" $ do
      map fromEnum [Red, Green, Blue] `shouldBe` [2, 4, 8]
      map fromEnum [Low, High] `shouldBe` [-1, 1]
    it "should have succ and pred in the order of definition" $ do
      map succ [Red, Green] `shouldBe` [Green, Blue]
      map pred [Green, Blue] `shouldBe` [Red, Green]
    it "should be understood by a C++ function" $
      mapM (color_code . fromIntegral . fromEnum) [Red, Green, Blue]
        `shouldReturn` [100, 200, 300]
