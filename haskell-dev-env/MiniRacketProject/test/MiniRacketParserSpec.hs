module MiniRacketParserSpec where 

import Test.Hspec
import Parser
import Expr 
import MiniRacketParser
import Error

type ParseResult = Either ErrorType (Expr, String)

expr :: Either ErrorType (a2, b) -> a2
expr (Right (e, _)) = e 
expr (Left (SyntaxError msg)) = error msg
expr (Left (ParseError msg)) = error msg
expr (Left NoParse) = error "no matching parse"
expr _ = error "expr in MiniRacketParser.hs is not fully implemented yet..."

--  tests taken from Aldo's repo, thank you sir

spec :: Spec 
spec = do 
    describe "Part 1: parse literals" $ do
        it "parses number: 1235" $ 
            parseString "1235" `shouldBe` Right (LiteralExpr (IntValue 1235),"")
        it "parses negative numbers: -12235" $
            parseString "-12235" `shouldBe` Right (LiteralExpr (IntValue (-12235)), "")
        it "parses true" $
            parseString "true" `shouldBe` Right (LiteralExpr (BoolValue True),"")
        it "parses false" $
            parseString "false" `shouldBe` Right (LiteralExpr (BoolValue False), "")

    describe "Part 1: parse bool op" $ do
        it "parses bool op: and" $
            parse parseBoolOp "and" `shouldBe` Right (And, "")
        it "parses bool op: or" $
            parse parseBoolOp "or" `shouldBe` Right (Or, "")

    describe "Part 1: parse not" $ do
        it "parses not: not true" $
            parseString "(not true)" `shouldBe` Right (NotExpr (LiteralExpr (BoolValue True)),"")
        it "parses not: not (false)" $
            parseString "(not (false))" `shouldBe` Right (NotExpr (LiteralExpr (BoolValue False)),"")

    describe "Part 1: parse and" $ do
        it "parses and: and true false" $
            parseString "(and false true)" `shouldBe` Right (BoolExpr And [LiteralExpr (BoolValue False),LiteralExpr (BoolValue True)],"")
        it "parses and: and true false (false)" $
            parseString "(and true false (false))" `shouldBe` Right (BoolExpr And [LiteralExpr (BoolValue True),LiteralExpr (BoolValue False), LiteralExpr (BoolValue False)],"")

    describe "Part 1: parse or" $ do
        it "parses or: or true false" $
            parseString "(or true false)" `shouldBe` Right (BoolExpr Or [LiteralExpr (BoolValue True),LiteralExpr (BoolValue False)],"")
        it "parses or: or true false (false)" $
            parseString "(or true false (false))" `shouldBe` Right (BoolExpr Or [LiteralExpr (BoolValue True),LiteralExpr (BoolValue False), LiteralExpr (BoolValue False)],"")

    describe "Part 1: parse comp" $ do
        it "parses <: < 1 2" $
            parseString "(< 1 2)" `shouldBe` Right (CompExpr Lt (LiteralExpr (IntValue 1)) (LiteralExpr (IntValue 2)),"")
        it "parses equal?: equal? 1 2" $
            parseString "(equal? 1 2)" `shouldBe` Right (CompExpr Eq (LiteralExpr (IntValue 1)) (LiteralExpr (IntValue 2)),"")
        it "parses equal?: equal? true false" $
            parseString "(equal? true false)" `shouldBe` Right (CompExpr Eq (LiteralExpr (BoolValue True)) (LiteralExpr (BoolValue False)),"")
        it "parses >: > 1 2" $
            parseString "(> 1 2)" `shouldBe` Right (CompExpr Gt (LiteralExpr (IntValue 1)) (LiteralExpr (IntValue 2)),"")
        it "parses <=: <= 1 2" $
            parseString "(<= 1 2)" `shouldBe` Right (CompExpr Le (LiteralExpr (IntValue 1)) (LiteralExpr (IntValue 2)),"")
        it "parses >=: >= 1 2" $
            parseString "(>= 1 2)" `shouldBe` Right (CompExpr Ge (LiteralExpr (IntValue 1)) (LiteralExpr (IntValue 2)),"")

    describe "Part 1: parse math op" $ do
        it "parses +" $
            parse parseMathOp "+" `shouldBe` Right (Add, "")
        it "parses -" $
            parse parseMathOp "-" `shouldBe` Right (Sub, "")
        it "parses *" $
            parse parseMathOp "*" `shouldBe` Right (Mul, "")
        it "parses div" $
            parse parseMathOp "div" `shouldBe` Right (Div, "")
        it "parses mod" $
            parse parseMathOp "mod" `shouldBe` Right (Mod, "")

    describe "Part 1: parse math expr" $ do
        it "parses math op: +" $
            parseString "(+ 1 2 3)" `shouldBe` Right (MathExpr Add [LiteralExpr (IntValue 1),LiteralExpr (IntValue 2),LiteralExpr (IntValue 3)],"")
        it "parses math op: -" $
            parseString "(- 1 3 4)" `shouldBe` Right (MathExpr Sub [LiteralExpr (IntValue 1),LiteralExpr (IntValue 3),LiteralExpr (IntValue 4)],"")
        it "parses math op: *" $
            parseString "(* 3 4)" `shouldBe` Right (MathExpr Mul [LiteralExpr (IntValue 3),LiteralExpr (IntValue 4)],"")
        it "parses math op: div" $
            parseString "(div 50 5)" `shouldBe` Right (MathExpr Div [LiteralExpr (IntValue 50),LiteralExpr (IntValue 5)],"")
        it "parses math op: mod" $
            parseString "(mod 10 3)" `shouldBe` Right (MathExpr Mod [LiteralExpr (IntValue 10),LiteralExpr (IntValue 3)],"")
    
    describe "Part 1: parse bool expr" $ do
        it "parses (and true true)" $
            parseString "(and true true)" `shouldBe` Right (BoolExpr And [LiteralExpr (BoolValue True),LiteralExpr (BoolValue True)],"")
        it "parses (or false true)" $
            parseString "(or false true)" `shouldBe` Right (BoolExpr Or [LiteralExpr (BoolValue False),LiteralExpr (BoolValue True)],"")
        it "parses (and true (and true false))" $
            parseString "(and true (and true false))" `shouldBe` Right (BoolExpr And [LiteralExpr (BoolValue True),BoolExpr And [LiteralExpr (BoolValue True),LiteralExpr (BoolValue False)]],"")
        it "parses (or (and true true (or false) false) true)" $
            parseString "(or (and true true (or false) false) true)" `shouldBe` Right (BoolExpr Or [BoolExpr And [LiteralExpr (BoolValue True),LiteralExpr (BoolValue True),BoolExpr Or [LiteralExpr (BoolValue False)],LiteralExpr (BoolValue False)],LiteralExpr (BoolValue True)],"")

    describe "Part 2: parse var expr" $ do
        it "parses var expr: x" $
            parseString "(x)" `shouldBe` Right (VarExpr "x","")
        it "parses var expr: test" $
            parseString "(test)" `shouldBe` Right (VarExpr "test","")
        it "parses var expr: name123" $
            parseString "(name123)" `shouldBe` Right (VarExpr "name123","")

    describe "Part 2: parse if expr" $ do
        it "parses if expr: if true 1 2" $
            parseString "(if true 1 2)" `shouldBe` Right (IfExpr (LiteralExpr (BoolValue True)) (LiteralExpr (IntValue 1)) (LiteralExpr (IntValue 2)),"")
        it "parses if expr: if false 1 2" $
            parseString "(if false 1 2)" `shouldBe` Right (IfExpr (LiteralExpr (BoolValue False)) (LiteralExpr (IntValue 1)) (LiteralExpr (IntValue 2)),"")
        it "parses if expr: if (or true false) (and true false) (or true false)" $
            parseString "(if (or true false) (and true false) (or true false))" `shouldBe` Right (IfExpr (BoolExpr Or [LiteralExpr (BoolValue True),LiteralExpr (BoolValue False)]) (BoolExpr And [LiteralExpr (BoolValue True),LiteralExpr (BoolValue False)]) (BoolExpr Or [LiteralExpr (BoolValue True),LiteralExpr (BoolValue False)]),"")

    describe "Part 2: parse let expr" $ do
        it "parses let expr: let (x 5) 5" $
            parseString "(let (x 5) 5)" `shouldBe` Right (LetExpr "x" (LiteralExpr (IntValue 5)) (LiteralExpr (IntValue 5)),"")
        it "parses let expr: let (x (+ 1 5)) (if (< 10 2) true false))" $
            parseString "(let (x (+ 1 5)) (if (< 10 2) true false)))" `shouldBe` Right (LetExpr "x" (MathExpr Add [LiteralExpr (IntValue 1),LiteralExpr (IntValue 5)]) (IfExpr (CompExpr Lt (LiteralExpr (IntValue 10)) (LiteralExpr (IntValue 2))) (LiteralExpr (BoolValue True)) (LiteralExpr (BoolValue False))),")")
        it "parses let expr: let (x 2) (if (>= x 0) (+ x 40) 0))" $
            parseString "(let (x 2) (if (>= x 0) (+ x 40) 0)))" `shouldBe` Right (LetExpr "x" (LiteralExpr (IntValue 2)) (IfExpr (CompExpr Ge (VarExpr "x") (LiteralExpr (IntValue 0))) (MathExpr Add [VarExpr "x",LiteralExpr (IntValue 40)]) (LiteralExpr (IntValue 0))),")")

    describe "Part 3: parse lambda expr" $ do
        it "parses lambda expr: (lambda (x) (+ x 1))" $
            parseString "(lambda (x) (+ x 1))" `shouldBe` Right (LambdaExpr "x" (MathExpr Add [VarExpr "x", LiteralExpr (IntValue 1)]),"")
        it "parses multi-argument lambda expr: (lambda (x y) (+ x y))" $
            parseString "(lambda (x y) (+ x y))" `shouldBe` Right (LambdaExpr "x" (LambdaExpr "y" (MathExpr Add [VarExpr "x", VarExpr "y"])),"")
        it "parses zero-argument lambda expr: (lambda () 10)" $
            parseString "(lambda () 10)" `shouldBe` Right (LiteralExpr (IntValue 10),"")
        it "parses lambda expr with nested lambda: (lambda (x) (lambda (y) (+ x y)))" $
            parseString "(lambda (x) (lambda (y) (+ x y)))" `shouldBe` Right (LambdaExpr "x" (LambdaExpr "y" (MathExpr Add [VarExpr "x", VarExpr "y"])),"")

    describe "Part 3: parse apply expr" $ do
        it "parses apply expr: ((lambda (x) (+ x 1)) 2)" $
            parseString "((lambda (x) (+ x 1)) 2)" `shouldBe` Right (ApplyExpr (LambdaExpr "x" (MathExpr Add [VarExpr "x", LiteralExpr (IntValue 1)])) (LiteralExpr (IntValue 2)),"")
        it "parses apply expr with let: (let (f (lambda (x) (+ x 1))) (f 2))" $
            parseString "(let (f (lambda (x) (+ x 1))) (f 2))" `shouldBe` Right (LetExpr "f" (LambdaExpr "x" (MathExpr Add [VarExpr "x", LiteralExpr (IntValue 1)])) (ApplyExpr (VarExpr "f") (LiteralExpr (IntValue 2))),"")
        it "parses multi-argument apply expr: ((lambda (x) (lambda (y) (+ x y))) 5 10)" $
            parseString "((lambda (x) (lambda (y) (+ x y))) 5 10)" `shouldBe` Right (ApplyExpr (ApplyExpr (LambdaExpr "x" (LambdaExpr "y" (MathExpr Add [VarExpr "x", VarExpr "y"]))) (LiteralExpr (IntValue 5))) (LiteralExpr (IntValue 10)),"")
        it "parses apply expr with nested calls: (f (g 1) 2)" $
            parseString "(f (g 1) 2)" `shouldBe` Right (ApplyExpr (ApplyExpr (VarExpr "f") (ApplyExpr (VarExpr "g") (LiteralExpr (IntValue 1)))) (LiteralExpr (IntValue 2)),"")

