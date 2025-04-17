module DailyFourSpec where

import Test.Hspec
import DailyFour

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "zip3Lists" $ do
    context "zip3Lists [1, 2, 3] ['a', 'b', 'c'] [4, 5, 6]" $
      it "should be [(1,'a',4),(2,'b',5),(3,'c',6)]" $
        zip3Lists [1, 2, 3] ['a', 'b', 'c'] [4, 5, 6] `shouldBe` [(1,'a',4),(2,'b',5),(3,'c',6)]
    context "zip3Lists [True, False] [10, 20] ['x', 'y']" $
      it "should be [(True,10,'x'),(False,20,'y')]" $
        zip3Lists [True, False] [10, 20] ['x', 'y'] `shouldBe` [(True,10,'x'),(False,20,'y')]
    context "zip3Lists [] [] []" $
      it "should be []" $
        (zip3Lists [] [] [] :: [(Int, Int, Int)]) `shouldBe` [] -- need to tell the compiler to interpret empty lists as Int lists to avoid type problems

  describe "unzipTriples" $ do
    context "unzipTriples [(1,2,3), (4, 5, 6), (7, 8, 9)]" $
      it "should be ([1,4,7],[2,5,8],[3,6,9])" $
        unzipTriples [(1,2,3), (4, 5, 6), (7, 8, 9)] `shouldBe` ([1,4,7],[2,5,8],[3,6,9])
    context "unzipTriples [('a', True, 0.5), ('b', False, 1.0)]" $
      it "should be ([\'a\',\'b\'],[True,False],[0.5,1.0])" $
        unzipTriples [('a', True, 0.5), ('b', False, 1.0)] `shouldBe` (['a','b'],[True,False],[0.5,1.0])
    context "unzipTriples []" $
      it "should be ([],[],[])" $
        (unzipTriples ([] :: [(Int, Int, Int)])) `shouldBe` ([],[],[])

  describe "mergeSorted3" $ do
    context "mergeSorted3 [2, 3, 5] [1, 8] [-1, 0, 4, 10]" $
      it "should be [-1,0,1,2,3,4,5,8,10]" $
        mergeSorted3 [2, 3, 5] [1, 8] [-1, 0, 4, 10] `shouldBe` [-1,0,1,2,3,4,5,8,10]
    context "mergeSorted3 [10, 20, 30] [] [5, 15, 25]" $
      it "should be [5,10,15,20,25,30]" $
        mergeSorted3 [10, 20, 30] [] [5, 15, 25] `shouldBe` [5,10,15,20,25,30]
    context "mergeSorted3 [] [] []" $
      it "should be []" $
        (mergeSorted3 ([] :: [Int]) [] []) `shouldBe` []