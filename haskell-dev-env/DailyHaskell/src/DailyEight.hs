module DailyEight where

findSmallest :: (Ord a) => [a] -> Maybe a
findSmallest [] = Nothing
findSmallest (x:xs) = Just (foldr (\n min -> if n < min then n else min) x xs)

allTrue :: [Bool] -> Maybe Bool
allTrue [] = Nothing
allTrue l = Just (foldr (\x acc -> acc && x) True l)

countAllVotes :: [Maybe Bool] -> (Int,Int,Int)
countAllVotes l = foldr (\v (abstain,yay,nay) -> case v of
				Nothing -> (abstain + 1, yay, nay)
				Just True -> (abstain, yay + 1, nay)
				Just False -> (abstain, yay, nay + 1)) (0,0,0) l
				

