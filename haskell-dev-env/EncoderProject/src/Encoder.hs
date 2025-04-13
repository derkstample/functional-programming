module Encoder where


-- removeChar: consumes a single character and a string. Produces a new string with all instances of the character removed.
-- parameters:
--	Char -> String : the character to remove and input string.
-- returns:
--	String : the character-removed string.
removeChar :: Char -> String -> String
removeChar _ "" = ""
removeChar c (x:xs) =
    if c == x
    then removeChar c xs
    else x : removeChar c xs
	
-- removeWhitespace:  consumes a string. Produces a new string with all spaces, tabs, new line characters, and carriage returns removed.
-- parameters:
--	String : the string to remove whitespaces from.
-- returns:
--	String : the trimmed string.
removeWhitespace :: String -> String
removeWhitespace =
	removeChar ' ' . removeChar '\t' . removeChar '\n'
	
-- removePunctuation: consumes a string. Produces a new string with all commas, periods, parentheses, square brackets, and curly brackets removed.
-- parameters:
--	String : the string to trim.
-- returns:
--	String : the trimmed string.
removePunctuation :: String -> String
removePunctuation =
	removeChar ',' . removeChar '.' . removeChar '(' . removeChar ')'
	. removeChar '[' . removeChar ']' . removeChar '{' . removeChar '}'
	
-- charsToAscii: consumes a string. Produces a new list containing the ASCII values of the characters in the given string.
-- parameters:
--	String : the list of chars to convert to ASCII.
-- returns:
--	[Int] : the list of ASCII values.
charsToAscii :: String -> [Int]
charsToAscii "" = []
charsToAscii (x:xs) =
	fromEnum x : charsToAscii xs
	
-- asciiToChars: consumes a list of integers (which are assumed to be valid ASCII values). Produces a new list of characters created from the ASCII values.
-- parameters:
--	[Int] : the list of ASCII values.
-- returns:
--	String : the corresponding string.
asciiToChars :: [Int] -> String
asciiToChars [] = ""
asciiToChars (x:xs) =
	toEnum x : asciiToChars xs
	
-- shiftInts: consumes an integer (the shift value) and a list of integers (which are assumed to be valid ASCII values). Produces a new list of integers where each value in the given list has been increased by the shift value (modulo 128).
-- parameters:
--	Int -> [Int] : the shift value and list of ASCII values to shift.
-- returns:
--	[Int] : the shifted list.
shiftInts :: Int -> [Int] -> [Int]
shiftInts _ [] = []
shiftInts m (x:xs) =
	(x + m) `mod` 128 : shiftInts m xs
	
-- shiftMessage: consumes an integer (the shift value) and a string (the message). Produces a new string which is the encrypted message where each character has been shifted by the shift value in the ASCII encoding. 
-- parameters: 
--	Int -> String : the shift value and string to shift.
-- returns:
--	String : the shifted message.
shiftMessage :: Int -> String -> String
shiftMessage n = asciiToChars . shiftInts n . charsToAscii -- this seems infinitely easier than a non-composition method

-- removeAllChars: takes a list of characters to be removed and uses `elem` with filter to see if the character is in this list and excludes it if so..
-- parameters:
--	[Char] -> [Char] : the list of excluded characters and the string to filter.
-- returns:
--	[Char] : the filtered string.
removeAllChars :: [Char] -> [Char] -> [Char]
removeAllChars ex l =
	filter (\n -> not (n `elem` ex)) l -- lambda expressions! fun
-- is this faster than composition??
-- comparing to func. composition using removeChar:
-- let the length of the input string be n, the number of characters to check for be k (e.g., for removeWhitespace k=3)
-- a single call to removeChar needs to compare the char against each char in the string (so O(n)),
-- composing k many of these results in O(k*n).
-- for removeAllChars, we need to iterate through each element of the input list (since the predicate check is element-by-element)
-- So we start at O(n). Now, for each predicate check (elem), we need to compare our element against each element of the exclusion list.
-- note that the exclusion list has cardinality k. Thus, removeAllChars runs in O(k*n), the same as function composition.

