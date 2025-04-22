module DailyFive where

import Data.Char

-- multPairs: consumes a list of pairs of integers and produces a list of the products of each pair. 
-- parameters:
--  [(Int,Int)] : the list of integer pairs.
-- returns:
--  [Int] : the list of pair products.
multPairs :: [(Int,Int)] -> [Int]
multPairs pairs = map (\(x,y) -> x * y) pairs

-- squareList:  consumes a list of Integers as input and produces a new list of pairs of Integers. The resulting pairs are the original Integer and the square of that integer.
-- parameters:
--  [Int] : the list of integers to square.
-- returns:
--  [(Int,Int)] : the list of pairs, with x coordinate the original integer and y coordinate the square of it.
squareList :: [Int] -> [(Int,Int)]
squareList l = map (\n -> (n,n*n)) l

-- findLowercase: consumes a list of String and produces a list of Bool. An entry in the produced list is True if the corresponding String starts with a lower case character and False otherwise. 
-- parameters: 
--  [String] : the list of strings.
-- returns:
--  [Bool] : the list of booleans corresponding to whether or not the string starts with a lowercase letter.
findLowercase :: [String] -> [Bool]
findLowercase l = map (\s -> isLower (head s)) l

-- this function: takes a list, negates each element in the list, finds the cosine of each element, finds the tangent of that value, and builds a new list with the result in it. 
-- parameters:
--  [Double] : the list of numbers to process.
-- returns:
--  [Double] : the processed list.
functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList :: [Double] -> [Double]
functionThatTakesAListNegatesEachElementFindsTheCosineFindsTheTangentOfThatAndBuildsANewList = map (tan . cos . negate)
