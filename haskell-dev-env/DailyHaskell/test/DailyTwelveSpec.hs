module DailyTwelveSpec where

import Test.Hspec
import DailyTwelve
import Data.Char
import Data.Maybe

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "firstAppLaw" $ do
    context "firstAppLaw (Just ('c', 35))" $
      it "should be True" $
        firstAppLaw (Just ('c', 35)) `shouldBe` True
    context "firstAppLaw ([2, 3, 5, 7, 11])" $
      it "should be True" $
        firstAppLaw [2, 3, 5, 7, 11] `shouldBe` True
    context "firstAppLaw (Nothing :: Maybe Int)" $
      it "should be True" $
        firstAppLaw (Nothing :: Maybe Int) `shouldBe` True

  describe "secondAppLaw" $ do
    context "secondAppLaw (+1) 5" $
      it "should be True" $
        secondAppLaw (+1) 5 `shouldBe` True
    context "secondAppLaw (*2) 3" $
      it "should be True" $
        secondAppLaw (*2) 3 `shouldBe` True
    context "secondAppLaw (:1) []" $
      it "should be True" $
        secondAppLaw (++[1]) ([]::[Int]) `shouldBe` True

  describe "thirdAppLaw" $ do
    context "thirdAppLaw (Just (+1)) 5" $
      it "should be True" $
        thirdAppLaw (Just (+1)) 5 `shouldBe` True
    context "thirdAppLaw [(+1)] 5" $
      it "should be True" $
        thirdAppLaw [(+1)] 5 `shouldBe` True
    context "thirdAppLaw (Nothing :: Maybe (Int -> Int)) 5" $
      it "should be True" $
        thirdAppLaw (Nothing :: Maybe (Int -> Int)) 5 `shouldBe` True

  describe "fourthAppLaw" $ do
    context "fourthAppLaw (Just show) (Just (+1)) (Just 5)" $
      it "should be True" $
        fourthAppLaw (Just show) (Just (+1)) (Just 5) `shouldBe` True
    context "fourthAppLaw [show] [(+1)] [5]" $
      it "should be True" $
        fourthAppLaw [show] [(+1)] [5] `shouldBe` True
    context "fourthAppLaw (Just show) (Nothing :: Maybe (Int -> Int)) (Just 5)" $
      it "should be True" $
        fourthAppLaw (Just show) (Nothing :: Maybe (Int -> Int)) (Just 5) `shouldBe` True
