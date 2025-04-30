module DailyEightSpec where

import Test.Hspec
import DailyEight

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "findSmallest" $ do
    context "findSmallest []" $
      it "should be Nothing" $
        findSmallest ([]::[Int]) `shouldBe` Nothing
    context "findSmallest [1,2,3,4,5]" $
      it "should be Just 1" $
        findSmallest [1,2,3,4,5] `shouldBe` Just 1
    context "findSmallest [3,4,3,3,2,3]" $
      it "should be Just 2" $
        findSmallest [3,4,3,3,2,3] `shouldBe` Just 2
  describe "allTrue" $ do
    context "allTrue []" $
      it "should be Nothing" $
        allTrue ([]::[Bool]) `shouldBe` Nothing
    context "allTrue [True,True,True]" $
      it "should be Just True" $
        allTrue [True,True,True] `shouldBe` Just True
    context "allTrue [True,False,True]" $
      it "should be Just False" $
        allTrue [True,False,True] `shouldBe` Just False
  describe "countAllVotes" $ do
    context "countAllVotes []" $
      it "should be (0,0,0)" $
        countAllVotes ([]::[Maybe Bool]) `shouldBe` (0,0,0)
    context "countAllVotes [Nothing,Just True,Just False]" $
      it "should be (1,1,1)" $
        countAllVotes [Nothing,Just True,Just False] `shouldBe` (1,1,1)
    context "countAllVotes [Just True,Just True,Just True,Nothing]" $
      it "should be (1,3,0)" $
        countAllVotes [Just True,Just True,Just True,Nothing] `shouldBe` (1,3,0)