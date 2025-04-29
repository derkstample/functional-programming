module DailySeven where

-- findLongest: consumes a list of words (strings) and produces the first word whose length is longer than or equal to the length of each of the other words in the given list. Returns the empty string if the given list is empty.
-- parameters:
--  [String] : the list of strings to find the longest of
-- returns:
--  String : the longest word
findLongest :: [String] -> String
findLongest l = foldr (\x longest -> if length x > length longest then x else longest) "" l

-- anyLarger: consumes an Integer and a list of Integers. Produces True if any of the Integers in the list are equal to or larger than the given Integer and False otherwise. 
-- parameters:
--  Int : the value to compare against the rest of the list against
--  [Int] : the input list
-- returns:
--  Bool : True if any of the Integers in the list are equal to or larger than the given Integer and False otherwise
anyLarger :: Int -> [Int] -> Bool
anyLarger n l = foldr (\x acc -> (x > n) || acc) False l

-- allNames: consumes a list of tuples which each contain a first name and last name of a person. Produces a single string which contains all of the first names and last names separated by commas.
-- parameters:
--  [(String,String)] : the input list of first name, last name tuples
-- returns:
--  String : the string of names separated by commas
allNames :: [(String,String)] -> String
allNames [] = "" -- need to do this cause init calls errors on empty strings
allNames l = init (init (foldr (\(first,last) acc -> first ++ " " ++ last ++ ", " ++ acc) "" l)) -- kinda a goofy way to do this.. but init is useful!