module DailyEleven where

-- firstFunctorLaw: returns true if the first functor law (fmap id functor = id functor) holds for a functor value
-- parameters:
--	(Eq (f a), Functor f) => f a : the functor value
-- returns:
--	Bool : True if the first functor law holds for a functor value, False else
firstFunctorLaw :: (Eq (f a), Functor f) => f a -> Bool
firstFunctorLaw functor = fmap id functor == id functor

-- secondFunctorLaw: returns true if the second functor law (fmap (f . g) functor = fmap f (fmap g functor)) holds for two functions and a functor that are passed to it. 
-- parameters:
--	(Eq (f c), Functor f) => (b -> c) : the first function
--	(Eq (f c), Functor f) => (a -> b) : the second function
--	(Eq (f c), Functor f) => f a : the functor value
-- returns:
--	Bool : True if the second functor law holds, False else 
secondFunctorLaw :: (Eq (f c), Functor f) => (b -> c) -> (a -> b) -> f a -> Bool
secondFunctorLaw f g functor = fmap (f . g) functor == fmap f (fmap g functor)

