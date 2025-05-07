module DailyTenSpec where

import Test.Hspec
import DailyTen

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "allLefts" $ do
    context "allLefts [Left 1, Right 2, Left 3]" $
      it "should be [1, 3]" $
        allLefts [Left 1, Right 2, Left 3] `shouldBe` [1,3]
    context "allLefts [Right \"nada\", Right \"no\"]" $
      it "should be []" $
        allLefts [Right "nada", Right "no"] `shouldBe` ([]::[String])
    context "allLefts [Left 1, Left 2, Left 3]" $
      it "should be [1,2,3]" $
        allLefts [Left 1, Left 2, Left 3] `shouldBe` [1,2,3]

  describe "produceStringOrSum" $ do
    context "produceStringOrSum (Left \"hello\") (Left \"goodbye\")" $
      it "should be (Left \"hello\")" $
        produceStringOrSum (Left "hello") (Left "goodbye") `shouldBe` (Left "hello")
    context "produceStringOrSum (Left \"hello\") (Right 2)" $
      it "should be (Left \"hello\")" $
        produceStringOrSum (Left "hello") (Right 2) `shouldBe` (Left "hello")
    context "produceStringOrSum (Right 2) (Left \"hello\")" $
      it "should be (Left \"hello\")" $
        produceStringOrSum (Right 2) (Left "hello") `shouldBe` (Left "hello")
    context "produceStringOrSum (Right 2) (Right 2)" $
      it "should be (Right 4)" $
        produceStringOrSum (Right 2) (Right 2) `shouldBe` (Right 4)

  describe "sumListOfEither" $ do
    context "sumListOfEither [(Right 1),(Right 2),(Right 3)]" $
      it "should be (Right 6)" $
        sumListOfEither [(Right 1),(Right 2),(Right 3)] `shouldBe` (Right 6)
    context "sumListOfEither [(Right 1),(Left \"two\"),(Right 3)]" $
      it "should be (Left \"two\")" $
        sumListOfEither [(Right 1),(Left "two"),(Right 3)] `shouldBe` (Left "two")
    context "sumListOfEither []" $
      it "should be (Right 0)" $
        sumListOfEither ([]::[Either String Int]) `shouldBe` (Right 0)
    context "sumListOfEither [(Right 1),(Left \"two\"),(Left \"three\")]" $
      it "should be (Left \"two\")" $
        sumListOfEither [(Right 1),(Left "two"),(Left "three")] `shouldBe` (Left "two")

