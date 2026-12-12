module Example where

empty :: a -> [b]
empty _ = []

localPolyGuard u | let ys = empty u, ints <- (ys :: [Int]), bools <- (ys :: [Bool]) = (ints,bools)
