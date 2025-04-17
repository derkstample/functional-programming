module DailyFour where

-- zip3Lists: takes three lists as arguments and creates a list of tuples. Each tuple consists of the elements from each list consecutively.
-- parameters: 
-- 	[a] -> [b] -> [c] : the three (polymorphic) lists to zip together
-- returns:
-- 	[(a,b,c)] : the zipped list of triples
zip3Lists :: [a] -> [b] -> [c] -> [(a,b,c)]
zip3Lists [] [] [] = []
zip3Lists (x:xs) (y:ys) (z:zs) = -- assume the lists are the same length
	(x,y,z) : zip3Lists xs ys zs
	
-- unzipTriples: takes a list of triples and produces a tuple of three lists. Each of the resulting lists consists of the first elements of the triples, the second elements of the triples, and the third elements of the triples.
-- parameters:
--	[(a,b,c)] : the zipped list of triples that we will unzip.
-- returns:
--	([a],[b],[c]) : the triple of unzipped lists.
unzipTriples :: [(a,b,c)] -> ([a],[b],[c])
unzipTriples [] = ([],[],[])
unzipTriples ((x,y,z):rest) =
	let (xs,ys,zs) = unzipTriples rest
	in (x:xs,y:ys,z:zs)
	
-- mergeSorted3: takes 3 lists which are in sorted order and merges them so that the final list is sorted in increasing order.
-- parameters:
--	Ord a => [a] -> [a] -> [a] : the three sorted lists that we will merge.
-- returns:
--	[a] : the merged list of sorted elements.
mergeSorted3 :: Ord a => [a] -> [a] -> [a] -> [a]
mergeSorted3 [] [] [] = []
mergeSorted3 [] ys zs = mergeSorted2 ys zs
mergeSorted3 xs [] zs = mergeSorted2 xs zs
mergeSorted3 xs ys [] = mergeSorted2 xs ys
mergeSorted3 (x:xs) (y:ys) (z:zs)
	| x <= y && x <= z = x : mergeSorted3 xs (y:ys) (z:zs)
	| y <= x && y <= z = y : mergeSorted3 (x:xs) ys (z:zs)
	| otherwise	   = z : mergeSorted3 (x:xs) (y:ys) zs
	
-- mergeSorted2: helper for mergeSorted3, sorts 2 lists
-- parameters: 
--	Ord a => [a] -> [a] : the two lists to merge.
-- returns:
--	[a] : the merged list.
mergeSorted2 :: Ord a => [a] -> [a] -> [a] 
mergeSorted2 [] [] = []
mergeSorted2 [] ys = ys
mergeSorted2 xs [] = xs
mergeSorted2 (x:xs) (y:ys)
	| x <= y 	= x : mergeSorted2 xs (y:ys)
	| otherwise	= y : mergeSorted2 (x:xs) ys
