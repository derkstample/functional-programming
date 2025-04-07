
module DailyOneSpec where

import Test.Hspec
import DailyOne

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "quadratic" $ do
    context "quadratic 0 0 0 1" $
      it "should be 0" $
        (quadratic 0 0 0 1) `shouldBe` 0

    context "quadratic 0 0 1 0" $
      it "should be 0" $
        (quadratic 0 0 1 0) `shouldBe` 0

    context "quadratic 0 1 0 0" $
      it "should be 0" $
        (quadratic 0 1 0 0) `shouldBe` 0

    context "quadratic 1 0 0 0" $
      it "should be 1" $
        (quadratic 1 0 0 0) `shouldBe` 1

    context "quadratic 1 2 3 4" $
      it "should be 57" $
        (quadratic 1 2 3 4) `shouldBe` 57
      
    context "quadratic 4 3 2 1" $
      it "should be 9" $
        (quadratic 4 3 2 1) `shouldBe` 9
      
    context "quadratic 8 4 2 1" $
      it "should be 14" $
        (quadratic 8 4 2 1) `shouldBe` 14

  describe "scaleVector" $ do
    context "scaleVector 5 (1,0)" $
      it "should be (5, 0)" $
        (scaleVector 5 (1, 0)) `shouldBe` (5, 0)

    context "scaleVector 10 (0,1)" $
      it "should be (0, 10)" $
        (scaleVector 10 (0, 1)) `shouldBe` (0, 10)

    context "scaleVector 0 (1,1)" $
      it "should be (0, 0)" $
        (scaleVector 0 (0, 0)) `shouldBe` (0, 0)

    context "scaleVector 3 (2,3)" $
      it "should be (6, 9)" $
        (scaleVector 3 (2, 3)) `shouldBe` (6, 9)

    context "scaleVector 3 (2,3)" $
      it "should be (6, 9)" $
        (scaleVector 3 (2, 3)) `shouldBe` (6, 9)

    context "scaleVector -1 (1,2)" $
      it "should be (-1, -2)" $
        (scaleVector (-1) (1, 2)) `shouldBe` (-1, -2)

    context "scaleVector 2 (0,-5)" $
      it "should be (0, -10)" $
        (scaleVector 2 (0, -5)) `shouldBe` (0, -10)

    context "scaleVector 4 (-2,-3)" $
      it "should be (-8, -12)" $
        (scaleVector 4 (-2, -3)) `shouldBe` (-8, -12)

  describe "tripleDistance" $ do
    context "tripleDistance (0,0,1) (0,0,0)" $
      it "should be 1.0" $
        (tripleDistance (0, 0, 1) (0, 0, 0)) `shouldBe` 1.0 

    context "tripleDistance (0,0,1) (0,0,-1)" $
      it "should be 2.0" $
        (tripleDistance (0, 0, 1) (0, 0, -1)) `shouldBe` 2.0 

    context "tripleDistance (0,0,1) (0,1,0)" $
      it "should be sqrt(2)" $
        (tripleDistance (0, 0, 1) (0, 1, 0)) `shouldBe` 
           (sqrt ((0 - 0)^2 + (0 - 1)^2 + (1 - 0)^2))

    context "tripleDistance (1,2,3) (1,2,3)" $
      it "should be 0.0" $
        (tripleDistance (1, 2, 3) (1, 2, 3)) `shouldBe` 0.0

    context "tripleDistance (0,0,0) (1,1,1)" $
      it "should be sqrt(3)" $
        (tripleDistance (0, 0, 0) (1, 1, 1)) `shouldBe` sqrt 3

    context "tripleDistance (-1,-2,-3) (4,0,3)" $
      it "should be sqrt(125)" $
        (tripleDistance (-1, -2, -3) (4, 0, 3)) `shouldBe` sqrt 65