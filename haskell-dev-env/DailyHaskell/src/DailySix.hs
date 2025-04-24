module DailySix where

-- shorterThan: consumes a number and a list of words. Produces a list of the words whose length is shorter than or equal to the given number.
-- parameters:
--	Int : the length threshold
--	[String] : the list of words to filter
-- returns:
--	[String] : the list of words shorter than the filter
shorterThan :: Int -> [String] -> [String]
shorterThan n l = filter (\s -> length s <= n) l

-- removeMultiples: consumes a number and a list of numbers. Produces a list where the multiples of the given number have been removed. 
-- parameters:
--	Int : the number to remove multiples of
--	[Int] : the list of numbers to remove multiples of
-- returns:
--	[Int] : the filtered list
removeMultiples :: Int -> [Int] -> [Int]
removeMultiples n l = filter (\x -> x `mod` n /= 0) l

-- onlyJust: consumes a list of Maybe a and produces a list where all values of Nothing have been eliminated. 
-- parameters:
--	[Maybe a] : the list of Maybes to remove Nothings from
-- returns:
--	[Maybe a] : the list of Just a remaining
onlyJust :: [Maybe a] -> [Maybe a]
onlyJust l = filter (\x -> case x of
			Just _ -> True
			Nothing -> False) l

-- allAnswers: if any call of the function parameter returns Nothing, then allAnswers only returns Nothing. Otherwise, allAnswers collects the results into a list and returns Just this result.
-- parameters:
--	(a -> Maybe b) : the function that returns a Maybe
--	[a] : the input list to apply the input function to
-- returns:
--	Maybe [b] : the list of either Just b's or Nothing
allAnswers :: (a -> Maybe b) -> [a] -> Maybe [b]
allAnswers f l = foldr (\x acc -> case f x of -- check what f(x) is,
                                  Nothing -> Nothing -- if Nothing, this iteration of foldr should be Nothing
                                  Just y  -> case acc of -- if Just something, we need to check the accumulator
                                               Nothing -> Nothing -- if acc was nothing, propogate forward
                                               Just ys -> Just (y : ys)) (Just []) l -- else append to the list (also start with Just [])
