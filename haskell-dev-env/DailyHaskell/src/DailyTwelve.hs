module DailyTwelve where

-- firstAppLaw : returns true if the first applicative law (pure id <*> x = x) holds for an applicative value.
-- parameters:
--  (Eq (f a),Applicative f) => f a : the applicative value
-- returns:
--  Bool : pure id <*> x == x
firstAppLaw :: (Eq (f a),Applicative f) => f a -> Bool
firstAppLaw x = (pure id <*> x) == x

-- secondLeft : helper function for secondAppLaw. Evaluates pure g <*> pure x
-- parameters: 
--  (a -> b) : the input function g
--  a : the input value x
-- returns:
--  [b] : pure g <*> pure x
secondLeft :: (a -> b) -> a -> [b]
secondLeft g x = pure g <*> pure x

-- secondRight : helper function for secondAppLaw. Evaluates pure (g x)
-- parameters:
--  (a -> b) : the input function g
--  a : the input value x
-- returns:
--  [b] : pure (g x)
secondRight :: (a -> b) -> a -> [b]
secondRight g x = pure (g x)

-- secondAppLaw : returns true if left hand side of the law equals the right hand side of the law (i.e. pure g <*> pure x = pure (g x))
-- parameters: 
--  Eq b => (a -> b) : the input function g
--  a : the input value x
-- returns:
--  Bool : pure g <*> pure x == pure (g x)
secondAppLaw :: Eq b => (a -> b) -> a -> Bool
secondAppLaw g x = secondLeft g x == secondRight g x

-- thirdAppLaw : eturns true if the third applicative law (x <*> pure y = pure (\g -> g y) <*> x) holds for an applicative value.
-- parameters: 
--  (Eq (f b), Applicative f) => f (a -> b) : the applicative input function
--  a : the input value x
-- returns:
--  Bool : x <*> pure y == pure (\g -> g y) <*> xfff
thirdAppLaw :: (Eq (f b), Applicative f) => f (a -> b) -> a -> Bool
thirdAppLaw x y = (x <*> pure y) == (pure (\g -> g y) <*> x)

-- fourthAppLaw : returns true if the fourth applicative law (x <*> (y <*> z) = (pure (.) <*> x <*> y) <*> z) holds for an applicative value.
-- parameters: 
--  (Eq (f c), Applicative f) => f (b -> c) : the applicative input function x
--  (Eq (f c), Applicative f) => f (a -> b) : the applicative input function y
--  (Eq (f c), Applicative f) => f a : the applicative input value z
-- returns:
--  Bool : x <*> (y <*> z) == (pure (.) <*> x <*> y) <*> z
fourthAppLaw :: (Eq (f c), Applicative f) => f (b -> c) -> f (a -> b) -> f a -> Bool
fourthAppLaw x y z = (x <*> (y <*> z)) == ((pure (.) <*> x <*> y) <*> z)