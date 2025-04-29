module DailySevenSpec where

import Test.Hspec
import DailySeven

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "findLongest" $ do
    context "findLongest [\"cat\",\"do\",\"epic\",\"big\"]" $
      it "should be \"epic\"" $
        findLongest ["cat","do","epic","big"] `shouldBe` "epic"
    context "findLongest []" $
      it "should be \"\"" $
        findLongest [] `shouldBe` ""
    context "findLongest [\"1\",\"huh\",\"two\",\"squig\",\"banks\"]" $
      it "should be \"banks\"" $
        findLongest ["1","huh","two","squig","banks"] `shouldBe` "banks"
  describe "anyLarger" $ do
    context "anyLarger 5 [1,2,3,4]" $
      it "should be False" $
        anyLarger 5 [1,2,3,4] `shouldBe` False
    context "anyLarger 2 [1,1,3,1,1]" $
      it "should be True" $
        anyLarger 2 [1,1,3,1,1] `shouldBe` True
    context "anyLarger 3 []" $
      it "should be False" $
        anyLarger 3 [] `shouldBe` False
  describe "allNames" $ do
    context "allNames [(\"kermit\",\"the frog\"),(\"bugs\",\"bunny\")]" $
      it "should be \"kermit the frog, bugs bunny\"" $
        allNames [("kermit","the frog"),("bugs","bunny")] `shouldBe` "kermit the frog, bugs bunny"
    context "allNames []" $
      it "should be \"\"" $
        allNames [] `shouldBe` ""
    context "allNames [(\"big\",\"pig\")]" $
      it "should be \"big pig\"" $
        allNames [("big","pig")] `shouldBe` "big pig"