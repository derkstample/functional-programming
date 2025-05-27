module EvalSpec where


import Test.Hspec
import Parser
import Expr
import MiniRacketParser

import Eval
import Error

type ParseResult = Either ErrorType (Expr, String)

spec :: Spec
spec = do
    describe "Part 1: eval expressions" $ do
        it "evaluates number: 1235" $ 
            evalString "1235" `shouldBe` Right (IntValue 1235)
        it "evaluates negative numbers: -12235" $
            evalString "-12235" `shouldBe` Right (IntValue (-12235))
        it "evaluates true" $
            evalString "true" `shouldBe` Right (BoolValue True)
        it "evaluates false" $
            evalString "false" `shouldBe` Right (BoolValue False)
    
    describe "Part 1: eval literals" $ do
        it "evaluates number: 1235" $
            evalString "1235" `shouldBe` Right (IntValue 1235)
        it "evaluates number: -12235" $
            evalString "-12235" `shouldBe` Right (IntValue (-12235))
        it "evaluates number: true" $
            evalString "true" `shouldBe` Right (BoolValue True)
        it "evaluates number: false" $
            evalString "false" `shouldBe` Right (BoolValue False)
    
    describe "Part 1: eval not" $ do
        it "evaluates not: not true" $
            evalString "(not true)" `shouldBe` Right (BoolValue False)
        it "evaluates not: not false" $
            evalString "(not false)" `shouldBe` Right (BoolValue True)
    
    describe "Part 1: eval and" $ do
        it "evaluates and: and true false" $
            evalString "(and false true)" `shouldBe` Right (BoolValue False)
        it "evaluates and: and true false false" $
            evalString "(and true false false)" `shouldBe` Right (BoolValue False)
        it "evaluates and: and true true" $
            evalString "(and true true)" `shouldBe` Right (BoolValue True)
    
    describe "Part 1: eval or" $ do
        it "evaluates or: or true false" $
            evalString "(or true false)" `shouldBe` Right (BoolValue True)
        it "evaluates or: or false false false" $
            evalString "(or false false false))" `shouldBe` Right (BoolValue False)

    describe "Part 1: eval comp" $ do
        it "evaluates <: < 1 2" $
            evalString "(< 1 2)" `shouldBe` Right (BoolValue True)
        it "evaluates <: < 1 1" $
            evalString "(< 1 1)" `shouldBe` Right (BoolValue False)
        it "evaluates equal?: equal? 1 2" $
            evalString "(equal? 1 2)" `shouldBe` Right (BoolValue False)
        it "evaluates equal?: equal? true false" $
            evalString "(equal? true false)" `shouldBe` Right (BoolValue False)
        it "evaluates >: > 1 2" $
            evalString "(> 1 2)" `shouldBe` Right (BoolValue False)
        it "evaluates >: > 1 1" $
            evalString "(> 1 1)" `shouldBe` Right (BoolValue False)
        it "evaluates <=: <= 1 2" $
            evalString "(<= 1 2)" `shouldBe` Right (BoolValue True)
        it "evaluates <=: <= 1 1" $
            evalString "(<= 1 1)" `shouldBe` Right (BoolValue True)
        it "evaluates >=: >= 1 2" $
            evalString "(>= 1 2)" `shouldBe` Right (BoolValue False)
        it "evaluates >=: >= 1 1" $
            evalString "(>= 1 1)" `shouldBe` Right (BoolValue True)

    describe "Part 1: eval math expr" $ do
        it "evaluates math op: +" $
            evalString "(+ 1 2 3)" `shouldBe` Right (IntValue 6)
        it "evaluates math op: -" $
            evalString "(- 1 3 4)" `shouldBe` Right (IntValue (-6))
        it "evaluates math op: *" $
            evalString "(* 3 4)" `shouldBe` Right (IntValue 12)
        it "evaluates math op: div" $
            evalString "(div 50 5)" `shouldBe` Right (IntValue 10)
        it "evaluates math op: mod" $
            evalString "(mod 10 3)" `shouldBe` Right (IntValue 1)
        
    describe "Part 1: eval bool expr" $ do
        it "evaluates (and true true)" $
            evalString "(and true true)" `shouldBe` Right (BoolValue True)
        it "evaluates (or false true)" $
            evalString "(or false true)" `shouldBe` Right (BoolValue True)
        it "evaluates (and true (and true false))" $
            evalString "(and true (and true false))" `shouldBe` Right (BoolValue False)
        it "evaluates (or (and true true (or false) false) true)" $
            evalString "(or (and true true (or false) false) true)" `shouldBe` Right (BoolValue True)
    
    describe "Part 2 eval if expr: " $ do
        it "evaluates if expr: if true 1 2" $
            evalString "(if true 1 2)" `shouldBe` Right (IntValue 1)
        it "evaluates if expr: if false 1 2" $
            evalString "(if false 1 2)" `shouldBe` Right (IntValue 2)
        it "evaluates if expr: if (or true false) (and true false) (or true false)" $
            evalString "(if (or true false) (and true false) (or true false))" `shouldBe` Right (BoolValue False)

    describe "Part 2: eval let expr" $ do
        it "evaluates let expr: let (x 5) 5" $
            evalString "(let (x 5) 5)" `shouldBe` Right (IntValue 5)
        it "evaluates let expr: let (x (+ 1 5)) (if (< 10 2) true false))" $
            evalString "(let (x (+ 1 5)) (if (< 10 2) true false)))" `shouldBe` Right (BoolValue False)
        it "evaluates let expr: let (x 2) (if (>= x 0) (+ x 40) 0))" $
            evalString "(let (x 2) (if (>= x 0) (+ x 40) 0)))" `shouldBe` Right (IntValue 42)
