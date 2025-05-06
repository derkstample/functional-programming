module TypeClasses where

-- #1
data Vec = Vec [Double]

-- #2
instance Show Vec where
    -- show: print a Vec as "Vec " + the list of components 
    show (Vec xs) = "Vec " ++ show xs

-- #3
instance Num Vec where
    -- componentwise addition
    -- I'm assuming you don't need me to lay out the parameters and types of addition
    (Vec xs) + (Vec ys) = Vec (zipWith (+) xs ys)

    -- componentwise subtraction
    (Vec xs) - (Vec ys) = Vec (zipWith (-) xs ys)
    
    -- componentwise multiplication
    (Vec xs) * (Vec ys) = Vec (zipWith (*) xs ys)

    -- componentwise negation
    negate (Vec xs) = Vec (map (*(-1)) xs)

    -- componentwise absolute value
    abs (Vec xs) = Vec (map (abs) xs)
    
    -- signum: returns Vec [1.0] if the sum of the components is positive, Vec [-1.0] if negative, Vec [0.0] otherwise
    signum (Vec xs) = let s = sum xs in
                    if s < 0.0 then (Vec [-1.0])
                    else if s > 0.0 then (Vec [1.0])
                    else (Vec [0.0])
         -- kind of a weird way of doing this... but how else should I? +1 if all components are positive, 0 if all are 0, and -1 otherwise? also, has to return a vec... so I just did a 1 dimensional vector
    
    -- fromInteger: convert an integer to a Vec (repeated value)
    fromInteger n = Vec (repeat (fromInteger n))

-- #4
instance Eq Vec where
    -- I implemented each function of a class that was specified when running ":i [classname]" in ghci
    (Vec xs) == (Vec ys) = length xs == length ys && and (zipWith (==) xs ys) -- need to ensure that lengths are equal!
    (Vec xs) /= (Vec ys) = length xs /= length ys || or (zipWith (/=) xs ys) -- demorgan rolling in his grave

-- #5
instance Ord Vec where
    -- okay so there's kind of an annoying amount of ambiguity regarding this implementation
    --  the way I see it, there are a few ways to sort n-dimensional vectors:
    --      1. by the sum of the individual components
    --      2. by magnitude
    --      3. by a single element (first component probably)
    --      4. weird stuff like mean, median, geometric mean
    -- for any of these, it's up to us whether or not the cardinalities of the vectors need to be the same
    -- it would make sense to refuse to compare differently sized vectors, but then we make a partial ordering, and I'm not sure if the Ord typeclass likes that
    compare (Vec xs) (Vec ys) = if xs == ys then EQ
                                else if xs <= ys then LT
                                else GT
    -- so I gave up and just went with whatever Haskell thinks lists of Doubles short be ordered by

    (Vec xs) < (Vec ys) = case compare xs ys of {LT -> True; _ -> False} -- taken from the Ord source code at https://downloads.haskell.org/~ghc/6.10.2/docs/html/libraries/base/src/GHC-Classes.html#compare
    (Vec xs) <= (Vec ys) = case compare xs ys of {GT -> False; _ -> True}
    (Vec xs) > (Vec ys) = case compare xs ys of {GT -> True; _ -> False}
    (Vec xs) >= (Vec ys) = case compare xs ys of {LT -> False; _ -> True}
    max (Vec xs) (Vec ys) = if xs <= ys then (Vec ys) else (Vec xs)
    min (Vec xs) (Vec ys) = if xs <= ys then (Vec xs) else (Vec ys)

-- #6
class VecT a where
    -- define the type of the magnitude function
    magnitude :: a -> Double

-- #7
instance VecT Vec where
    -- magnitude: return the pythagorean magnitude of the vector
    magnitude (Vec xs) = sqrt (sum (map (^2) xs))

-- #8
instance Semigroup Vec where
    -- set the associative operation of the semigroup to addition
    (<>) = (+)
    -- i wonder... is there a class for full-blown groups? rings and fields?

-- #9
instance Monoid Vec where
    mempty = Vec (repeat 0) -- just repeat 0 as many times as necessary
    -- since we have already instantiated Vec as a Semigroup, mappend and moncat are already defined
