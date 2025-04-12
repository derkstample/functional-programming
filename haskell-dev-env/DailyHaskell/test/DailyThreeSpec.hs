
module DailyThreeSpec where

import Test.Hspec
import DailyThree

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "removeAllExcept" $ do
    context "removeAllExcept 'a' ['b','a','c','a']" $
      it "should be ['a','a']" $
        (removeAllExcept 'a' ['b','a','c','a']) `shouldBe` ['a','a']
    context "removeAllExcept 1 [2,3,4,5,6,7]" $
      it "should be []" $
        (removeAllExcept 1 [2,3,4,5,6,7]) `shouldBe` []
  describe "countOccurrences" $ do
    context "countOccurrences 'a' ['a','b','a','c']" $
      it "should be 2" $
        (countOccurrences 'a' ['a','b','a','c']) `shouldBe` 2
    context "countOccurrences 1 [2,4,5,2]" $
      it "should be 0" $
        (countOccurrences 1 [2,4,5,2]) `shouldBe` 0
  describe "substitute" $ do
    context "substitute 3 4 [1,2,3,4]" $
      it "should be [1,2,4,4]" $
        (substitute 3 4 [1,2,3,4]) `shouldBe` [1,2,4,4]
    context "substitute 'c' 'm' ['c','a','t']" $
      it "should be ['m','a','t']" $
        (substitute 'c' 'm' ['c','a','t']) `shouldBe` ['m','a','t']
  describe "setListDiff" $ do
    context "setListDiff [1,3,5] [1,2,3,4,5,6,7]" $
      it "should be [2,4,6,7]" $
        (setListDiff [1,3,5] [1,2,3,4,5,6,7]) `shouldBe` [2,4,6,7]
    context "setListDiff [] [1,0,1]" $
      it "should be [0,1]" $
        (setListDiff [] [1,0,1]) `shouldBe` [0,1]