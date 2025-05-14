module DailyElevenSpec where

import Test.Hspec
import DailyEleven
import Data.Char
import Data.Maybe

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "firstFunctorLaw" $ do
    context "firstFunctorLaw (Just ('c',35))" $
      it "should be True" $
        firstFunctorLaw (Just ('c',35)) `shouldBe` True
    context "firstFunctorLaw [2,3,5,7,11]" $
      it "should be True" $
      	firstFunctorLaw [2,3,5,7,11] `shouldBe` True
  describe "secondFunctorLaw" $ do
    context "secondFunctorLaw isAlpha fst (Just ('c',35))" $
      it "should be True" $
      	secondFunctorLaw isAlpha fst (Just ('c',35)) `shouldBe` True
    context "secondFunctorLaw chr (+96) [2,3,5,7,11]" $
      it "should be True" $
      	secondFunctorLaw chr (+96) [2,3,5,7,11] `shouldBe` True
  describe "Either String (Maybe Integer)" $ do
    context "firstFunctorLaw (Right Nothing)" $
      it "should be True" $
        firstFunctorLaw ((Right Nothing) :: Either String (Maybe Integer)) `shouldBe` True
    context "secondFunctorLaw isJust (fmap (+1)) (Right Nothing)" $
      it "should be True" $
        secondFunctorLaw isJust (fmap (+1)) ((Right Nothing) :: Either String (Maybe Integer)) `shouldBe` True
    context "firstFunctorLaw (Right (Just 42))" $
      it "should be True" $
      	firstFunctorLaw (Right (Just 42) :: Either String (Maybe Integer)) `shouldBe` True
    context "secondFunctorLaw isJust (fmap (+1)) (Right (Just 42))" $
      it "should be True" $
      	secondFunctorLaw isJust (fmap (+1)) (Right (Just 42) :: Either String (Maybe Integer)) `shouldBe` True
    context "firstFunctorLaw (Left \"error\")" $
      it "should be True" $
        firstFunctorLaw ((Left "error") :: Either String (Maybe Integer)) `shouldBe` True
    context "secondFunctorLaw isJust (fmap (+1)) (Left \"error\")" $
      it "should be True" $
        secondFunctorLaw isJust (fmap (+1)) ((Left "error") :: Either String (Maybe Integer)) `shouldBe` True
