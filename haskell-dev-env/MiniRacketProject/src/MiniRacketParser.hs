module MiniRacketParser where

import Parser
import Expr
import Control.Applicative
import Error ( ErrorType ) 

parseBool :: Parser Bool
parseBool = do
        parseKeyword "true"
        return True
        <|> do
            parseKeyword "false"
            return False


-- parse binary bool operations
parseBoolOp :: Parser BoolOp
parseBoolOp = 
    do parseKeyword "and" >> return And
    <|> do parseKeyword "or" >> return Or
    

-- parse math operations and return the MathOp
parseMathOp :: Parser MathOp
parseMathOp =
    do spacedSymbol "+" >> return Add
    <|> do spacedSymbol "-" >> return Sub -- need to make sure there's a trailing space to parse negative numbers correctly!
    <|> do spacedSymbol "*" >> return Mul
    <|> do parseKeyword "div" >> return Div
    <|> do parseKeyword "mod" >> return Mod
    

-- parse the comparison operations and return the corresponding  CompOp
parseCompOp :: Parser CompOp
parseCompOp = 
    do parseKeyword "equal?" >> return Eq
    <|> do spacedSymbol "<=" >> return Le -- upon further inspection it seems we need to use spacedSymbol instead of symbol in all Op cases
    <|> do spacedSymbol ">=" >> return Ge -- gotta do the equals ones first, otherwise Ge/Le will never get a chance to parse!
    <|> do spacedSymbol "<" >> return Lt 
    <|> do spacedSymbol ">" >> return Gt

-- a literal in MiniRacket is true, false, or a number
literal :: Parser Value
literal = do
    BoolValue <$> parseBool
    <|> IntValue <$> int -- int broke me, needs to eat spaces!!!!

-- parse a literal expression, which is just a literal
literalExpr :: Parser Expr
literalExpr = do
    LiteralExpr <$> literal


keywordList :: [String]
keywordList = ["false", "true", "not", "and", "or", "div", "mod", "equal?", "if","let","lambda"]

-- try to parse a keyword, otherwise it is a variable, this can be
-- used to check if the identifier we see (i.e., variable name) is
-- actually a keyword, which is not legal
parseKeyword :: String -> Parser String
parseKeyword keyword = do
    -- all keywords follow the identifier rules, so we'll use that
    name <- identifier
    if name `elem` keywordList && keyword == name
    then return name
    else failParse $ "saw " ++ name ++ ", expected " ++ keyword


-- parse not expressions, note that "not" is a keyword
notExpr :: Parser Expr
notExpr = do
    parseKeyword "not"
    NotExpr <$> parseExpr 

-- a bool expression is the operator followed by one or more expressions
boolExpr :: Parser Expr
boolExpr = do BoolExpr <$> parseBoolOp <*> oneOrMore (parseExpr)
    
-- a math expression is the operator followed by one or more expressions
mathExpr :: Parser Expr
mathExpr = do MathExpr <$> parseMathOp <*> oneOrMore (parseExpr)

-- a comparison expression is the comparison operator
--   followed by two expressions
compExpr :: Parser Expr
compExpr = do CompExpr <$> parseCompOp <*> parseExpr <*> parseExpr

pairExpr :: Parser Expr
pairExpr = do
    expr1 <- parseExpr
    symbol "."
    PairExpr expr1 <$> parseExpr

-- note that this is syntactic sugar, cons is just replaced by a 
--    PairExpr abstract syntax tree 
consExpr :: Parser Expr 
consExpr = do 
    parseKeyword "cons"
    expr1 <- parseExpr 
    PairExpr expr1 <$> parseExpr 

parseParens :: Parser Expr -> Parser Expr
parseParens p = do
    symbol "("
    e <- p
    symbol ")"
    return e

-- the main parsing function which alternates between all
-- the options for possible expressions
parseExpr :: Parser Expr
parseExpr = do
    parseAtom
    <|> parseParens notExpr
    <|> parseParens boolExpr
    <|> parseParens mathExpr
    <|> parseParens ifExpr
    <|> parseParens letExpr
    <|> parseParens parseExpr
    <|> parseParens compExpr
    <|> parseParens pairExpr
    <|> parseParens consExpr
    <|> parseParens lambdaExpr
    <|> parseParens applyExpr

-- a helper function for testing parsing
--   To use simply type:
--      parseString "5" 
--   this will use the parseExpr Parser to parse the contents of str
parseString :: String -> Either ErrorType (Expr, String) 
parseString str = do 
    parse parseExpr str



-- Beginning of additions to MiniRacketParser.hs for Part 2 of the
--   MiniRacketProject

--   an atom is either a var, a literal, or a negated atom
parseAtom :: Parser Expr
parseAtom = do
    literalExpr
    <|> varExpr
    <|> negateAtom

-- negate an atom, we actually only have one choice here. Our
-- parsing already correctly handles negative numbers, and we
-- cannot have negative boolean values. This leaves variables, 
-- and for this we build a NegateExpr around the VarExpr.
negateAtom :: Parser Expr
negateAtom = do 
    symbol "-"
    NegateExpr <$> varExpr

-- parse a var expression, here we need to make sure that
-- the identifier is *not* a keyword before accepting it
-- i.e., we fail the parse if it is     
varExpr :: Parser Expr
varExpr = do
    name <- identifier
    if name `elem` keywordList -- use the same rules as parseKeyword, except not elem
    then failParse $ "keyword " ++ name ++ " cannot be used as a variable"
    else return (VarExpr name)

-- parse an if-expression, which begins with the keyword if,
-- and is followed by three expressions
ifExpr :: Parser Expr
ifExpr = do
    parseKeyword "if"
    condExpr <- parseExpr -- need to parse the three expressions first
    thenExpr <- parseExpr
    elseExpr <- parseExpr
    return (IfExpr condExpr thenExpr elseExpr)

-- a let expression begins with the keyword let, followed by
-- left parenthesis, then an identifier for the name 
-- to be bound, an expression to bind to that name, and a right
-- parenthesis, and then the body of the let expression
letExpr :: Parser Expr
letExpr = do
    parseKeyword "let" -- this part is pretty straightforward, just follow the instructions
    symbol "("
    varName <- identifier
    varExpr <- parseExpr
    symbol ")"
    bodyExpr <- parseExpr
    return (LetExpr varName varExpr bodyExpr)

-- Beginning of additions to MiniRacketParser.hs for Part 3 of the
--   MiniRacketProject

-- parse a lambda expression which is a lambda, argument, 
-- and body, with proper parenthesis around it
lambdaExpr :: Parser Expr
lambdaExpr = do
    parseKeyword "lambda"
    symbol "("
    varNames <- zeroOrMore identifier -- this lets us parse multiple (or zero) arg names
    symbol ")"
    bodyExpr <- parseExpr
    return (nestedLambda varNames bodyExpr)

-- helper func that turns a list of var names and body Expr into a nested LambdaExpr
nestedLambda :: [String] -> Expr -> Expr
nestedLambda [] body = body
nestedLambda (x:xs) body = LambdaExpr x (nestedLambda xs body) -- simple recursive LambdaExprs

-- This expression consists of a function which is being applied to 
--   a parameter expression.
applyExpr :: Parser Expr
applyExpr = do
    funcExpr <- parseExpr
    argExprs <- zeroOrMore parseExpr -- parse multiple (or zero) arg expressions
    return (nestedApply funcExpr argExprs)

-- helper func that turns a function expression and list of arg expressions into a nested ApplyExpr
nestedApply :: Expr -> [Expr] -> Expr
nestedApply func [] = func
nestedApply func (x:xs) = nestedApply (ApplyExpr func x) xs -- simple recursive ApplyExprs

-- End of additions to MiniRacketParser.hs for Part 3 of the
--   MiniRacketProject