
module DailyTwoSpec where

import Test.Hspec
import DailyTwo

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "every4th" $ do
    context "every4th [1..10]" $
      it "should be [4,8]" $
        (every4th [1..10]) `shouldBe` [4,8]
    context "every4th [0..20]" $
      it "should be [3,7,11,15,19]" $
        (every4th [0..20]) `shouldBe` [3,7,11,15,19]
  describe "tupleDotProduct" $ do
    context "tupleDotProduct [1..4] [1..4]" $
      it "should be 30" $
        (tupleDotProduct [1..4] [1..4]) `shouldBe` 30
    context "tupleDotProduct [0,1,0,1,0] [1,0,1,0,1]" $
      it "should be 0" $
        (tupleDotProduct [0,1,0,1,0] [1,0,1,0,1]) `shouldBe` 0
  describe "appendToEach" $ do
    context "appendToEach \"!!!\" [\"Hello\",\"Goodbye\"]" $
      it "should be [\"Hello!!!\",\"Goodbye!!!\"]" $
        (appendToEach "!!!" ["Hello","Goodbye"]) `shouldBe` ["Hello!!!","Goodbye!!!"]
    context "appendToEach \"\n\" [\"New\",\"Line?\"]" $
      it "should be [\"New\n\",\"Line?\n\"]" $
        (appendToEach "\n" ["New","Line?"]) `shouldBe` ["New\n","Line?\n"]
  describe "toSetList" $ do
    context "toSetList [5,1,2,3,3,4,5,5]" $
      it "should be [1,2,3,4,5]" $
        (toSetList [5,1,2,3,3,4,5,5]) `shouldBe` [1,2,3,4,5]
    context "toSetList [1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1]" $
      it "should be [1]" $
        (toSetList [1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1]) `shouldBe` [1]