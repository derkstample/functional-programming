module DailyTen where

-- allLefts: consumes a list of Either types and produce a list of any Left values.
-- parameters:
--	[Either a b] : the input list to filter
-- returns:
--	[a] : the Left values
allLefts :: [Either a b] -> [a]
allLefts l = foldr (\x acc -> case x of {Left x -> x : acc; _ -> acc}) [] l -- i gotta say, i'm really loving inline cases with foldr

-- produceStringOrSum: consumes two Either types. The function produces a String if either parameter is a String (the produced string is the first String parameter if both parameters are Strings). The function produces the sum of the two parameters if they are both integers.
-- parameters:
--	(Either String Int) : the first Either parameter
--	(Either String Int) : the second Either parameter
-- returns:
--	(Either String Int) : a String if either parameter is a String, the sum of the two parameters if they are both integers.
produceStringOrSum :: (Either String Int) -> (Either String Int) -> (Either String Int)
produceStringOrSum x y = case (x, y) of
		(Left x, Left y) -> Left x
		(Left x, Right y) -> Left x
		(Right x, Left y) -> Left y
		(Right x, Right y) -> Right (x + y)

-- sumListOfEither: consumes a list consisting of Either Strings or Integers and produces the first String in the list if there is one in the list or the sum of all the integers in the list if there are no Strings in the given list.
-- parameters:
--	[Either String Int] : the input list
-- returns:
--	(Either String Int) : the first String in the list if there is one in the list or the sum of all the integers in the list if there are no Strings in the given list.
sumListOfEither :: [Either String Int] -> (Either String Int)
sumListOfEither l =
	let (strings, ints) = (lefts l, rights l) in
		if length strings > 0
		then Left (head strings)
		else Right (sum ints)
	where lefts l = foldr (\x acc -> case x of {Left x -> x : acc; Right x -> acc}) [] l -- i think these are builtin to Data.Either? whatever, one line solutions
	      rights l = foldr (\x acc -> case x of {Left x -> acc; Right x -> x : acc}) [] l
