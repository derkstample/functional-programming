module DailyOne where

    -- 1. Quadratic function
    -- evaluates the quadratic a + bx + cx^2 at the given x value
    -- parameters:
    --  a, b, c :: Num a - coeffs of the quadratic
    --  x :: Num a - input value for which the quadratic is evaluated at
    -- returns:
    --  the result of the quadratic as a Num a
    quadratic :: Num a => a -> a -> a -> a -> a
    quadratic a b c x = a + (b * x) + (c * x * x)

    -- 2. Vector scaling function
    -- scales a 2D vector by a scalar multiplier
    -- parameters:
    --  s :: Num a - the scalar multiplier
    --  (x, y) :: (Num a,Num a) - the 2D vector tuple
    -- returns:
    --  a new 2D vector scaled by the scalar
    scaleVector :: Num a => a -> (a, a) -> (a, a)
    scaleVector s (x, y) = (s * x, s * y)

    -- 3. Cartesian distance function
    -- computes the cartesian distance between two 3D points
    -- parameters:
    --  (x1,y1,z1), (x2,y2,z2) :: (Floating a,Floating a) - triples representing 3D vectors
    -- returns:
    --  the distance between the two points as a Floating a
    tripleDistance :: Floating a => (a, a, a) -> (a, a, a) -> a
    tripleDistance (x1, y1, z1) (x2, y2, z2) =
        sqrt ((x2 - x1)^2 + (y2 - y1)^2 + (z2 - z1)^2)