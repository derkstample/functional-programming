module EncoderSpec where

import Test.Hspec
import Encoder

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "removeChar" $ do
    context "removeChar 'a' \"banana\"" $ 
      it "should be \"bnn\"" $ 
        removeChar 'a' "banana" `shouldBe` "bnn"
    context "removeChar 'x' \"banana\"" $ 
      it "should be \"banana\"" $ 
        removeChar 'x' "banana" `shouldBe` "banana"

  describe "removeWhitespace" $ do
    context "removeWhitespace \"a b\t\nc\"" $ 
      it "should be \"abc\"" $ 
        removeWhitespace "a b\t\nc" `shouldBe` "abc"
    context "removeWhitespace \"\"" $ 
      it "should be \"\"" $ 
        removeWhitespace "" `shouldBe` ""

  describe "removePunctuation" $ do
    context "removePunctuation \"(Hello, world...)\"" $ 
      it "should be \"Hello world\"" $ 
        removePunctuation "(Hello, world...)" `shouldBe` "Hello world"
    context "removePunctuation \"hello world\"" $ 
      it "should be \"hello world\"" $ 
        removePunctuation "hello world" `shouldBe` "hello world"

  describe "charsToAscii" $ do
    context "charsToAscii \"ABC\"" $ 
      it "should be [65, 66, 67]" $ 
        charsToAscii "ABC" `shouldBe` [65, 66, 67]
    context "charsToAscii \"\"" $ 
      it "should be []" $ 
        charsToAscii "" `shouldBe` []

  describe "asciiToChars" $ do
    context "asciiToChars [65, 66, 67]" $ 
      it "should be \"ABC\"" $ 
        asciiToChars [65, 66, 67] `shouldBe` "ABC"
    context "asciiToChars []" $ 
      it "should be \"\"" $ 
        asciiToChars [] `shouldBe` ""

  describe "shiftInts" $ do
    context "shiftInts 1 [65, 66, 67]" $ 
      it "should be [66, 67, 68]" $ 
        shiftInts 1 [65, 66, 67] `shouldBe` [66, 67, 68]
    context "shiftInts 5 []" $ 
      it "should be []" $ 
        shiftInts 5 [] `shouldBe` []

  describe "shiftMessage" $ do
    context "shiftMessage 1 \"ABC\"" $ 
      it "should be \"BCD\"" $ 
        shiftMessage 1 "ABC" `shouldBe` "BCD"
    context "shiftMessage 5 \"\"" $ 
      it "should be \"\"" $ 
        shiftMessage 5 "" `shouldBe` ""

  describe "removeAllChars" $ do
    context "removeAllChars \"aeiou\" \"banana\"" $ 
      it "should be \"bnn\"" $ 
        removeAllChars "aeiou" "banana" `shouldBe` "bnn"
    context "removeAllChars \"xyz\" \"banana\"" $ 
      it "should be \"banana\"" $ 
        removeAllChars "xyz" "banana" `shouldBe` "banana"

