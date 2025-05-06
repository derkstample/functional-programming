module DailyNine where

-- onlyNothing: produces True if the first parameter is applied to the elements of the second parameter and produces Nothing for each element. Otherwise onlyNothing produces False.
-- parameters: 
--	(a -> Maybe b) : the function to apply to the elements of the second parameter
--	[a] : the list to apply the function to
-- returns:
--	Bool: True if the first parameter is applied to the elements of the second parameter and produces Nothing for each element, False otherwise
onlyNothing :: (a-> Maybe b) -> [a] -> Bool
onlyNothing f l = foldr (\x acc -> acc && case f x of {Nothing -> True; _ -> False}) True l

-- firstAnswer: The first parameter is applied to elements of the second parameter in order until the first time it produces Just v for some v and then Just v is the result of firstAnswer. If the first argument returns Nothing for all the elements of the list, then firstAnswer returns Nothing.
-- parameters:
--	(a -> Maybe b) : the function to apply to the elements of the second parameter
--	[a] : the list to apply the function to
-- returns:
--	Maybe b : Just v, where v is the first non-Nothing value returned in the list, Nothing if no such value exists
firstAnswer :: (a-> Maybe b) -> [a] -> Maybe b
firstAnswer _ [] = Nothing
firstAnswer f (x:xs) = case f x of {Nothing -> firstAnswer f xs; _ -> f x}

-- allAnswers: The first parameter is applied to elements of the second parameter. If this produces Nothing for any element, then the result for allAnswers is Nothing. Otherwise, the first parameter applied to the elements of the second parameter will have produced Just lst1, Just lst2, ..., Just lstn and the result of allAnswers is Just lst, where lst is [lst1, lst2, ..., lstn].
-- parameters: 
--	(a -> Maybe [b]) : the function to apply to the second parameter
--	[a] : the list to apply the function to
-- returns:
--	Maybe [b] : Nothing if the function produces Nothing for any element, the list of Just elements otherwise
allAnswers :: (a-> Maybe [b]) -> [a] -> Maybe [b]
allAnswers f l = helper l []
   where
      helper [] acc = Just (reverse acc)
      helper (x:xs) acc = case f x of {Just vs -> helper xs (vs ++ acc); _ -> Nothing}
      

