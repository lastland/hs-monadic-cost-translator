module NewtonRaphson where

next :: Double -> Double -> Double
next n x = (x + n / x) / 2

-- Specialize the case study's repeatly (next n) to first-order recursion.
-- The seed is the first approximation; the tail suspends the Newton step.
approximations :: Double -> Double -> [Double]
approximations n x = x : approximations n (next n x)

-- These two bounds express abs delta <= eps using scalar primitives.
-- A NaN still fails the test, and equality at the threshold still succeeds.
withinTolerance :: Double -> Double -> Bool
withinTolerance eps delta = delta <= eps && -delta <= eps

-- Each test needs two cells. Keep the suffix starting at b for the next
-- comparison, but leave the rest untouched if this pair already qualifies.
within :: Double -> [Double] -> Double
within eps (a : suffix@(b : _))
    | withinTolerance eps (a - b) = b
    | otherwise = within eps suffix
within _ _ = error "within: expected two successive approximations"

relative :: Double -> [Double] -> Double
relative eps (a : suffix@(b : _))
    | withinTolerance eps (a / b - 1) = b
    | otherwise = relative eps suffix
relative _ _ = error "relative: expected two successive approximations"

sqrtNR :: Double -> Double -> Double -> Double
sqrtNR a0 eps n = within eps (approximations n a0)

relativesqrtNR :: Double -> Double -> Double -> Double
relativesqrtNR a0 eps n = relative eps (approximations n a0)

-- initial1 is the case study's half-input guess. Its other initializer
-- uses logBase and exponentiation, outside the translator's primitives.
initial1 :: Double -> Double
initial1 n = n / 2

sqrtNRHalf :: Double -> Double -> Double
sqrtNRHalf eps n = sqrtNR (initial1 n) eps n

relativesqrtNRHalf :: Double -> Double -> Double
relativesqrtNRHalf eps n = relativesqrtNR (initial1 n) eps n
