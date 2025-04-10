module DailyTwo where

-- every4th : takes a list and constructs a new list only consisting of every fourth element in it.
-- parameters:
--		[a] : list of any data type.
-- returns:
--		[a] : a list consisting of every 4th element in the input list.

every4th :: [a] -> [a] -- unconstrained list type (polymorphic)
every4th list =
	every4th_helper list 1

-- recursive helper function for every4th
every4th_helper :: [a] -> Int -> [a]
every4th_helper [] _ = []
every4th_helper (x:xs) i =
	if i `mod` 4 == 0
		then x : every4th_helper xs (i+1)
		else every4th_helper xs (i+1)

-- tupleDotProduct : takes two lists of numbers and finds the dot quotient between them.
-- parameters:
--		[Num] -> [Num] : the two input lists of numbers.
-- returns:
--		Num : the dot product of the two lists.
tupleDotProduct :: Num a => [a] -> [a] -> a -- need Num a constraint to perform mult/addition on them
tupleDotProduct [] [] = 0
tupleDotProduct (x:xs) (y:ys) =
	x * y + tupleDotProduct xs ys
	
-- appendToEach : takes a string and a list of strings, and produces a new list where the string is appended to each string in the list.
-- parameters:
--		String -> [String] : the string to postfix and list of strings to postfix to.
-- returns:
--		[String] : the list of postfixed strings.
appendToEach :: String -> [String] -> [String] -- okay apparently I don't understand type constraints yet, since "String s=>" didn't compile
appendToEach _ [] = []
appendToEach postfix (x:xs) =
	(x ++ postfix) : appendToEach postfix xs
	
-- toSetList : converts a list to a set representation so that all duplicated items are removed. 
-- parameters:
--		[Eq] : the list of comparable data to be set-ified.
-- returns:
--		[Eq] : the input list with duplicates removed.
toSetList :: Eq a => [a] -> [a] -- Eq 'cause all we need is to be able to call elem on the list
toSetList [] = []
toSetList (x:xs) =
	if x `elem` xs
		then toSetList xs
		else x : toSetList xs

