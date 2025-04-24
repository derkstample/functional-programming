module DailySixSpec where

import Test.Hspec
import DailySix

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "shorterThan" $ do
    context "shorterThan 4 [\"cat\", \"dog\", \"elephant\", \"bat\"]" $
      it "should be [\"cat\", \"dog\", \"bat\"]" $
        shorterThan 4 ["cat", "dog", "elephant", "bat"] `shouldBe` ["cat", "dog", "bat"]
    context "shorterThan 2 [\"a\", \"bb\", \"ccc\", \"dddd\"]" $
      it "should be [\"a\", \"bb\"]" $
        shorterThan 2 ["a", "bb", "ccc", "dddd"] `shouldBe` ["a", "bb"]
    context "shorterThan 0 [\"test\"]" $
      it "should be []" $
        shorterThan 0 ["test"] `shouldBe` []

  describe "removeMultiples" $ do
    context "removeMultiples 5 [3, 5, 10, 9, 15]" $
      it "should be [3, 9]" $
        removeMultiples 5 [3, 5, 10, 9, 15] `shouldBe` [3, 9]
    context "removeMultiples 3 [1, 2, 3, 4, 6, 9]" $
      it "should be [1, 2, 4]" $
        removeMultiples 3 [1, 2, 3, 4, 6, 9] `shouldBe` [1, 2, 4]
    context "removeMultiples 1 [1, 2, 3]" $
      it "should be []" $
        removeMultiples 1 [1, 2, 3] `shouldBe` []

  describe "onlyJust" $ do
    context "onlyJust [Nothing, Just 5, Nothing, Just 10]" $
      it "should be [Just 5, Just 10]" $
        onlyJust [Nothing, Just 5, Nothing, Just 10] `shouldBe` [Just 5, Just 10]
    context "onlyJust [Just 1, Nothing, Just 2, Just 3]" $
      it "should be [Just 1, Just 2, Just 3]" $
        onlyJust [Just 1, Nothing, Just 2, Just 3] `shouldBe` [Just 1, Just 2, Just 3]
    context "onlyJust [Nothing, Nothing]" $
      it "should be []" $
        onlyJust [(Nothing :: Maybe Int), Nothing] `shouldBe` []

  describe "allAnswers" $ do
    context "allAnswers (\\x -> if x > 0 then Just x else Nothing) [1, 2, 3]" $
      it "should be Just [1, 2, 3]" $
        allAnswers (\x -> if x > 0 then Just x else Nothing) [1, 2, 3] `shouldBe` Just [1, 2, 3]
    context "allAnswers (\\x -> if x > 0 then Just x else Nothing) [1, -2, 3]" $
      it "should be Nothing" $
        allAnswers (\x -> if x > 0 then Just x else Nothing) [1, -2, 3] `shouldBe` Nothing
    context "allAnswers (\\x -> if x `mod` 2 == 0 then Just x else Nothing) [2, 4, 6]" $
      it "should be Just [2, 4, 6]" $
        allAnswers (\x -> if x `mod` 2 == 0 then Just x else Nothing) [2, 4, 6] `shouldBe` Just [2, 4, 6]