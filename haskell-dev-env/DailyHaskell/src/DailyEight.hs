module DailyEight where

-- findSmallest: consumes a list and produce Nothing if the list is empty and Just v otherwise (where v is the smallest value in the list).
-- parameters:
--	(Ord a) => [a] : the input list
-- returns:
--	Maybe a : Nothing if the list is empty, Just a, the smallest value, otherwise
findSmallest :: (Ord a) => [a] -> Maybe a
findSmallest [] = Nothing
findSmallest (x:xs) = Just (foldr (\n min -> if n < min then n else min) x xs)

-- allTrue: consumes a list and produce Nothing if the list is empty, Just True if all of the elements of the list are True and Just False otherwise.
-- parameters:
--	[Bool] : the input list
-- returns:
--	Maybe Bool: Nothing if the list was empty, Just True if all of the elements of the list are True and Just False otherwise.
allTrue :: [Bool] -> Maybe Bool
allTrue [] = Nothing
allTrue l = Just (foldr (\x acc -> acc && x) True l)

-- countAllVotes: consumes a list of Maybe Bool. Each element in the list represents the vote of one political representative on a particular issue: Nothing denotes that the representative has not yet voted, Just True denotes a vote in favour, and Just False denotes a vote against the issue. The function returns a tuple with the number of representatives who have not yet voted, voted in favour, and voted against.
-- parameters:
--	[Maybe Bool] : the input list of votes
-- returns:
--	(Int,Int,Int) : the tuple of counted votes: Nothing denotes that the representative has not yet voted, Just True denotes a vote in favour, and Just False denotes a vote against the issue
countAllVotes :: [Maybe Bool] -> (Int,Int,Int)
countAllVotes l = foldr (\v (abstain,yay,nay) -> case v of
				Nothing -> (abstain + 1, yay, nay)
				Just True -> (abstain, yay + 1, nay)
				Just False -> (abstain, yay, nay + 1)) (0,0,0) l
				

