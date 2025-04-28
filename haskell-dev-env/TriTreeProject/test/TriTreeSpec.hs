module TriTreeSpec where

import Test.Hspec
import TriTree

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "search" $ do
    context "search 2 (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4))" $
      it "should be True" $
        search 2 (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) `shouldBe` True
    context "search 5 (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4))" $
      it "should be False" $
        search 5 (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) `shouldBe` False
    context "search 1 Empty" $
      it "should be False" $
        search 1 Empty `shouldBe` False

  describe "insert" $ do
    context "insert 5 Empty" $
      it "should be Leaf 5" $
        insert 5 Empty `shouldBe` Leaf 5
    context "insert 2 (Leaf 1)" $
      it "should be Node 1 2 Empty Empty Empty" $
        insert 2 (Leaf 1) `shouldBe` Node 1 2 Empty Empty Empty
    context "insert 2 (Node 1 3 Empty Empty Empty)" $
      it "should be Node 1 3 Empty (Leaf 2) Empty" $
        insert 2 (Node 1 3 Empty Empty Empty) `shouldBe` Node 1 3 Empty (Leaf 2) Empty

  describe "insertList" $ do
    context "insertList Empty []" $
      it "should be Empty" $
        insertList Empty ([]::[Int]) `shouldBe` Empty
    context "insertList Empty [1..5]" $
      it "should be Node 4 5 (Node 2 3 (Leaf 1) Empty Empty) Empty Empty" $
        insertList Empty [1..5] `shouldBe` (Node 4 5 (Node 2 3 (Leaf 1) Empty Empty) Empty Empty)
    context "insertList (Node 5 10 Empty Empty Empty) [2,8]" $
      it "should be (insert 8 (insert 2 (Node 5 10 Empty Empty Empty)))" $
        insertList (Node 5 10 Empty Empty Empty) [2, 8] `shouldBe` (insert 8 (insert 2 (Node 5 10 Empty Empty Empty))) -- too lazy to figure out what this should be

  describe "identical" $ do
    context "identical (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4))" $
      it "should be True" $
        identical (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) `shouldBe` True
    context "identical (Node 1 3 (Leaf 0) (Leaf 2) Empty) (Node 1 3 (Leaf 0) Empty (Leaf 4))" $
      it "should be False" $
        identical (Node 1 3 (Leaf 0) (Leaf 2) Empty) (Node 1 3 (Leaf 0) Empty (Leaf 4)) `shouldBe` False
    context "identical (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) Empty" $
      it "should be False" $ 
        identical (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) Empty `shouldBe` False

  describe "treeMap" $ do
    context "treeMap (+1) Empty" $
      it "should be Empty" $
        treeMap (+1) Empty `shouldBe` Empty
    context "treeMap (*2) (Leaf 5)" $
      it "should be Leaf 10" $
        treeMap (*2) (Leaf 5) `shouldBe` Leaf 10
    context "treeMap show (Node 1 5 (Leaf 0) Empty (Leaf 10))" $
      it "should be Node \"1\" \"5\" (Leaf \"0\") Empty (Leaf \"10\")" $
        treeMap show (Node 1 5 (Leaf 0) Empty (Leaf 10)) `shouldBe` Node "1" "5" (Leaf "0") Empty (Leaf "10")

  describe "treeFoldPreOrder" $ do
    context "treeFoldPreOrder (+) 0 Empty" $
      it "should be 0" $
        treeFoldPreOrder (+) 0 Empty `shouldBe` 0
    context "treeFoldPreOrder (++) \"Start: \" (Leaf \"End\")" $
      it "should be \"Start: End\"" $
        treeFoldPreOrder (++) "Start: " (Leaf "End") `shouldBe` "Start: End"
    context "treeFoldPreOrder (+) 0 (Node 1 5 (Leaf 2) Empty (Leaf 10))" $
      it "should be 18" $
        treeFoldPreOrder (+) 0 (Node 1 5 (Leaf 2) Empty (Leaf 10)) `shouldBe` 18
    context "treeFoldPreOrder (\\acc x -> acc ++ [x]) [] (Node 1 5 (Leaf 0) (Leaf 3) (Leaf 10))" $
      it "should be [1,5,0,3,10]" $
        treeFoldPreOrder (\acc x -> acc ++ [x]) [] (Node 1 5 (Leaf 0) (Leaf 3) (Leaf 10)) `shouldBe` [1,5,0,3,10]

  describe "treeFoldInOrder" $ do
    context "treeFoldInOrder (+) 0 Empty" $
      it "should be 0" $
        treeFoldInOrder (+) 0 Empty `shouldBe` 0
    context "treeFoldInOrder (++) \"Start: \" (Leaf \"End\")" $
      it "should be \"Start: End\"" $
        treeFoldInOrder (++) "Start: " (Leaf "End") `shouldBe` "Start: End"
    context "treeFoldInOrder (+) 0 (Node 1 5 (Leaf 2) Empty (Leaf 10))" $
      it "should be 18" $
        treeFoldInOrder (+) 0 (Node 1 5 (Leaf 2) Empty (Leaf 10)) `shouldBe` 18
    context "treeFoldInOrder (\\acc x -> acc ++ [x]) [] (Node 1 5 (Leaf 0) (Leaf 3) (Leaf 10))" $
      it "should be [0,1,3,5,10]" $
        treeFoldInOrder (\acc x -> acc ++ [x]) [] (Node 1 5 (Leaf 0) (Leaf 3) (Leaf 10)) `shouldBe` [0,1,3,5,10]

  describe "treeFoldPostOrder" $ do
    context "treeFoldPostOrder (+) 0 Empty" $
      it "should be 0" $
        treeFoldPostOrder (+) 0 Empty `shouldBe` 0
    context "treeFoldPostOrder (++) \"Start: \" (Leaf \"End\")" $
      it "should be \"Start: End\"" $
        treeFoldPostOrder (++) "Start: " (Leaf "End") `shouldBe` "Start: End"
    context "treeFoldPostOrder (+) 0 (Node 1 5 (Leaf 2) Empty (Leaf 10))" $
      it "should be 18" $
        treeFoldPostOrder (+) 0 (Node 1 5 (Leaf 2) Empty (Leaf 10)) `shouldBe` 18
    context "treeFoldPostOrder (\acc x -> acc ++ [x]) [] (Node 1 5 (Leaf 0) (Leaf 3) (Leaf 10))" $
      it "should be [0,3,10,1,5]" $
        treeFoldPostOrder (\acc x -> acc ++ [x]) [] (Node 1 5 (Leaf 0) (Leaf 3) (Leaf 10)) `shouldBe` [0,3,10,1,5]

  describe "delete" $ do
    context "delete 2 (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4))" $
      it "should be (Node 3 4 (Node 0 1 Empty Empty Empty) Empty Empty)" $
        delete 2 (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) `shouldBe` (Node 3 4 (Node 0 1 Empty Empty Empty) Empty Empty)
    context "delete 5 (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4))" $
      it "should be (Node 3 4 (Node 1 2 (Leaf 0) Empty Empty) Empty Empty)" $
        delete 5 (Node 1 3 (Leaf 0) (Leaf 2) (Leaf 4)) `shouldBe` (Node 3 4 (Node 1 2 (Leaf 0) Empty Empty) Empty Empty)
    context "delete 1 Empty" $
      it "should be Empty" $
        delete 1 Empty `shouldBe` Empty