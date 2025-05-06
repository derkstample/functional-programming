module TypeClassesSpec where

import Test.Hspec
import TypeClasses

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "instance Show Vec where" $ do
    context "Vec [1.0, 2.0, 3.0]" $
      it "should be \"Vec [1.0,2.0,3.0]\"" $
        show (Vec [1.0, 2.0, 3.0]) `shouldBe` "Vec [1.0,2.0,3.0]"
    context "Vec []" $
      it "should be \"Vec []\"" $
        show (Vec []) `shouldBe` "Vec []"
    context "Vec [0.0, -1.0, 2.5]" $
      it "should be \"Vec [0.0,-1.0,2.5]\"" $
        show (Vec [0.0, -1.0, 2.5]) `shouldBe` "Vec [0.0,-1.0,2.5]"

  describe "instance Num Vec where" $ do
    -- addition
    context "Vec [1.0, 2.0] + Vec [3.0, 4.0]" $
      it "should be Vec [4.0, 6.0]" $
        (Vec [1.0, 2.0] + Vec [3.0, 4.0]) `shouldBe` Vec [4.0, 6.0]
    context "Vec [0.0] + Vec [0.0]" $
      it "should be Vec [0.0]" $
        (Vec [0.0] + Vec [0.0]) `shouldBe` Vec [0.0]
    context "Vec [5.0] + Vec [-5.0]" $
      it "should be Vec [0.0]" $
        (Vec [5.0] + Vec [-5.0]) `shouldBe` Vec [0.0]
    -- subtraction
    context "Vec [5.0, 7.0] - Vec [2.0, 3.0]" $
      it "should be Vec [3.0, 4.0]" $
        (Vec [5.0, 7.0] - Vec [2.0, 3.0]) `shouldBe` Vec [3.0, 4.0]
    context "Vec [0.0] - Vec [0.0]" $
      it "should be Vec [0.0]" $
        (Vec [0.0] - Vec [0.0]) `shouldBe` Vec [0.0]
    context "Vec [2.0, 3.0] - Vec [3.0, 2.0]" $
      it "should be Vec [-1.0, 1.0]" $
        (Vec [2.0, 3.0] - Vec [3.0, 2.0]) `shouldBe` Vec [-1.0, 1.0]
    --multiplication
    context "Vec [1.0, 2.0] * Vec [3.0, 4.0]" $
      it "should be Vec [3.0, 8.0]" $
        (Vec [1.0, 2.0] * Vec [3.0, 4.0]) `shouldBe` Vec [3.0, 8.0]
    context "Vec [0.0, 2.0] * Vec [1.0, 0.0]" $
      it "should be Vec [0.0, 0.0]" $
        (Vec [0.0, 2.0] * Vec [1.0, 0.0]) `shouldBe` Vec [0.0, 0.0]
    context "Vec [2.0, 3.0] * Vec [0.5, 1.5]" $
      it "should be Vec [1.0, 4.5]" $
        (Vec [2.0, 3.0] * Vec [0.5, 1.5]) `shouldBe` Vec [1.0, 4.5]
    --negation
    context "negate (Vec [1.0, 2.0])" $
      it "should be Vec [-1.0, -2.0]" $
        negate (Vec [1.0, 2.0]) `shouldBe` Vec [-1.0, -2.0]
    context "negate (Vec [0.0])" $
      it "should be Vec [0.0]" $
        negate (Vec [0.0]) `shouldBe` Vec [0.0]
    context "negate (Vec [-1.0, 0.0, 1.0])" $
      it "should be Vec [1.0, 0.0, -1.0]" $
        negate (Vec [-1.0, 0.0, 1.0]) `shouldBe` Vec [1.0, 0.0, -1.0]
    --signum
    context "signum (Vec [1.0, 2.0])" $
      it "should be Vec [1.0]" $
        signum (Vec [1.0, 2.0]) `shouldBe` Vec [1.0]
    context "signum (Vec [0.0])" $
      it "should be Vec [0.0]" $
        signum (Vec [0.0]) `shouldBe` Vec [0.0]
    context "signum (Vec [-2.0, 0.0, 1.0])" $
      it "should be Vec [-1.0]" $
        signum (Vec [-2.0, 0.0, 1.0]) `shouldBe` Vec [-1.0]
    --fromInteger
    context "fromInteger 0" $
      it "should be [0.0, 0.0, 0.0]" $
        take 3 (let (Vec xs) = fromInteger 0 in xs) `shouldBe` ([0.0, 0.0, 0.0] :: [Double])
    context "fromInteger 3" $
      it "should be [3.0, 3.0, 3.0]" $
        take 3 (let (Vec xs) = fromInteger 3 in xs) `shouldBe` ([3.0, 3.0, 3.0] :: [Double])
    context "fromInteger -1" $
      it "should be [-1.0, -1.0, -1.0]" $
        take 3 (let (Vec xs) = fromInteger (-1) in xs) `shouldBe` ([-1.0, -1.0, -1.0] :: [Double])
        

  describe "instance Eq Vec where" $ do
    context "Vec [1.0, 2.0] == Vec [1.0, 3.0]" $
      it "should be False" $
        (Vec [1.0, 2.0] == Vec [1.0, 3.0]) `shouldBe` False
    context "Vec [1.0, 2.0] == Vec [1.0, 2.0]" $
      it "should be True" $
        (Vec [1.0, 2.0] == Vec [1.0, 2.0]) `shouldBe` True
    context "Vec [] /= Vec [1.0, 2.0]" $
      it "should be True" $
        (Vec [] /= Vec [1.0, 2.0]) `shouldBe` True

  describe "instance Ord Vec where" $ do
    context "Vec [1.0, 2.0] <= Vec [1.0, 3.0]" $
      it "should be True" $
        (Vec [1.0, 2.0] <= Vec [1.0, 3.0]) `shouldBe` True
    context "Vec [2.0, 3.0] > Vec [1.0, 2.0]" $
      it "should be True" $
        (Vec [2.0, 3.0] > Vec [1.0, 2.0]) `shouldBe` True
    context "max (Vec [-1.0, 2.0]) Vec ([1.0, 2.0])" $
      it "should be (Vec [1.0, 2.0])" $
        max (Vec [-1.0, 2.0]) (Vec [1.0, 2.0]) `shouldBe` (Vec [1.0, 2.0])

  describe "VecT magnitude" $ do
    context "magnitude (Vec [3.0, 4.0])" $
      it "should be 5.0" $
        magnitude (Vec [3.0, 4.0]) `shouldBe` 5.0
    context "magnitude (Vec [1.0, 2.0, 2.0])" $
      it "should be 3.0" $
        magnitude (Vec [1.0, 2.0, 2.0]) `shouldBe` 3.0
    context "magnitude (Vec [0.0, 0.0, 0.0])" $
      it "should be 0.0" $
        magnitude (Vec [0.0, 0.0, 0.0]) `shouldBe` 0.0

  describe "instance Semigroup Vec where" $ do
    context "Vec [1.0, 2.0] <> Vec [3.0, 4.0]" $
      it "should be Vec [4.0, 6.0]" $
        (Vec [1.0, 2.0] <> Vec [3.0, 4.0]) `shouldBe` Vec [4.0, 6.0]
    context "Vec [0.0] <> Vec [0.0]" $
      it "should be Vec [0.0]" $
        (Vec [0.0] <> Vec [0.0]) `shouldBe` Vec [0.0]
    context "Vec [5.0] <> Vec [-5.0]" $
      it "should be Vec [0.0]" $
        (Vec [5.0] <> Vec [-5.0]) `shouldBe` Vec [0.0]

  describe "instance Monoid Vec where" $ do
    context "take 3 mempty" $
      it "should be [0.0, 0.0, 0.0]" $
        take 3 (let (Vec xs) = mempty in xs) `shouldBe` [0.0, 0.0, 0.0]
    context "mappend (mempty :: Vec) (Vec [1.0, 2.0, 3.0])" $
      it "should be Vec [1.0, 2.0, 3.0]" $
        (mempty <> Vec [1.0, 2.0, 3.0]) `shouldBe` Vec [1.0, 2.0, 3.0]
    context "mappend (Vec [1.0, 2.0, 3.0]) mempty" $
      it "should be Vec [1.0, 2.0, 3.0]" $
        (Vec [1.0, 2.0, 3.0] <> mempty) `shouldBe` Vec [1.0, 2.0, 3.0]