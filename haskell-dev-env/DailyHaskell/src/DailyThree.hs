module DailyThree where

-- removeAllExcept: remove everything from the input list that is not equal to the given element.
-- parameters:
--	Eq -> [Eq] : the element to retain and the input list.
-- returns:
--	[Eq] : the input list containing only the given element.

removeAllExcept :: Eq a => a -> [a] -> [a]
removeAllExcept _ [] = []
removeAllExcept n (x:xs) =
	if n == x
	then x : removeAllExcept n xs
	else removeAllExcept n xs
	
-- countOccurrences: counts how many times a given element occurs in the given list.
-- parameters:
--	Eq -> [Eq] : the element to count and list to count it on.
-- returns:
--	Int : the number of occurences of the element in the input list.

countOccurrences :: Eq a => a -> [a] -> Int
countOccurrences _ [] = 0
countOccurrences a (x:xs) =
	if a == x
	then 1 + countOccurrences a xs
	else countOccurrences a xs

-- substitute: Replace all occurrences of the first argument with the second argument in the list and return the new list.
-- parameters:
--	Eq -> Eq -> [Eq] : the value to substitute, the value to replace it, and the input list.
-- returns:
--	[Eq] : the input list with values substituted
substitute :: Eq a => a -> a -> [a] -> [a]
substitute _ _ [] = []
substitute a b (x:xs) =
	if a == x
	then b : substitute a b xs
	else x : substitute a b xs


-- setListDiff: takes two lists and returns a list that has the contents of the 2nd list without the contents of the first list. I also made it return a set (i.e, duplicates are removed) since the name seems to imply that functionality.
-- parameters:
--	[Eq] -> [Eq] : the list of elements to remove, and the list to remove them from.
-- returns:
--	[Eq] : the set difference of the second and first input lists.
setListDiff :: Eq a => [a] -> [a] -> [a]
setListDiff _ [] = []
setListDiff l (x:xs) =
	if x `elem` l || x `elem` xs -- || x `elem` xs ensures that a set is returned (removes duplicate elements)
	then setListDiff l xs
	else x : setListDiff l xs

-- I'm awful nervous about the day when functions are more than a single if statement recursively