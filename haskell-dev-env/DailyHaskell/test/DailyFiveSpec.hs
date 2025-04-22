module DailyFiveSpec where

import Test.Hspec
import DailyFive

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "multPairs" $ do
    context "multPairs [(2, 3), (4, 5), (6, 7)]" $
      it "should be [6, 20, 42]" $
        multPairs [(2, 3), (4, 5), (6, 7)] `shouldBe` [6, 20, 42]
    context "multPairs [(0, 5), (1, 1), (-3, 3)]" $
      it "should be [0, 1, -9]" $
        multPairs [(0, 5), (1, 1), (-3, 3)] `shouldBe` [0, 1, -9]
    context "multPairs []" $
      it "should be []" $
        multPairs [] `shouldBe` []

  describe "squareList" $ do
    context "squareList [1, 2, 3]" $
      it "should be [(1, 1), (2, 4), (3, 9)]" $
        squareList [1, 2, 3] `shouldBe` [(1, 1), (2, 4), (3, 9)]
    context "squareList [-1, -2, -3]" $
      it "should be [(-1, 1), (-2, 4), (-3, 9)]" $
        squareList [-1, -2, -3] `shouldBe` [(-1, 1), (-2, 4), (-3, 9)]
    context "squareList []" $
      it "should be []" $
        squareList [] `shouldBe` []

  describe "findLowercase" $ do
    context "findLowercase [\"apple\", \"Banana\", \"cherry\"]" $
      it "should be [True, False, True]" $
        findLowercase ["apple", "Banana", "cherry"] `shouldBe` [True, False, True]
    context "findLowercase [\"DOG\", \"cat\", \"elephant\"]" $
      it "should be [False, True, True]" $
        findLowercase ["DOG", "cat", "elephant"] `shouldBe` [False, True, True]
    context "findLowercase []" $
      it "should be []" $
        findLowercase [] `shouldBe` []

  describe "functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList" $ do
    context "functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList [0, 1, 2]" $
      it "should be [1.5574077246549023,0.5998406268185329,-0.44195887384496496]" $
        functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList [0, 1, 2] `shouldBe` [1.5574077246549023,0.5998406268185329,-0.44195887384496496]
    context "functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList [-3, -2, -1]" $
      it "should be [-1.523651818079827,-0.44195887384496496,0.5998406268185329]" $
        functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList [-3, -2, -1] `shouldBe` [-1.523651818079827,-0.44195887384496496,0.5998406268185329]
    context "functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList []" $
      it "should be []" $
        functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList [] `shouldBe` []

