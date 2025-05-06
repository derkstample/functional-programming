module DailyNineSpec where

import Test.Hspec
import DailyNine

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "onlyNothing" $ do
    context "onlyNothing (\\x -> if x > 0 then Just x else Nothing) [-1,1,1]" $
      it "should be False" $
        onlyNothing (\x -> if x > 0 then Just x else Nothing) [-1,1,1] `shouldBe` False
    context "onlyNothing (\\x -> if x == 2 then Just x else Nothing) []" $
      it "should be True" $
        onlyNothing (\x -> if x == 2 then Just x else Nothing) [] `shouldBe` True
    context "onlyNothing (\\x -> if x == 2 then Just x else Nothing) [1,3,4,5,6]" $
      it "should be True" $
        onlyNothing (\x -> if x == 2 then Just x else Nothing) [1,3,4,5,6] `shouldBe` True

  describe "firstAnswer" $ do
    context "firstAnswer (\\x -> if x > 0 then Just x else Nothing) [-1,1,2,3]" $
      it "should be Just 1" $
        firstAnswer (\x -> if x > 0 then Just x else Nothing) [-1,1,2,3] `shouldBe` Just 1
    context "firstAnswer (\\x -> if x > 0 then Just x else Nothing) []" $
      it "should be Nothing" $
        firstAnswer (\x -> if x > 0 then Just x else Nothing) [] `shouldBe` Nothing
    context "firstAnswer (\\x -> if x > 0 then Just x else Nothing) [-1,-2,-3]" $
      it "should be Nothing" $
        firstAnswer (\x -> if x > 0 then Just x else Nothing) [-1,-2,-3] `shouldBe` Nothing

  describe "allAnswers" $ do
    context "allAnswers (\\x -> if x > 0 then Nothing else Just [-x]) [-1,-2,3]" $
      it "should be Nothing" $
        allAnswers (\x -> if x > 0 then Nothing else Just [-x]) [-1,-2,3] `shouldBe` Nothing
    context "allAnswers (\\x -> if x > 0 then Nothing else Just [-x]) [-1,-2,-3]" $
      it "should be Just [1,2,3]" $
        allAnswers (\x -> if x > 0 then Nothing else Just [-x]) [-1,-2,-3] `shouldBe` Just [1,2,3]
    context "allAnswers (\\x -> if x > 0 then Nothing else Just [x]) []" $
      it "should be Just []" $
        allAnswers (\x -> if x > 0 then Nothing else Just [-x]) [] `shouldBe` Just []

