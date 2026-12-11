module Example where

empty :: a -> [b]
empty _ = []

localPolyCase u = let ys = empty u in case (ys :: [Int]) of ints -> case (ys :: [Bool]) of bools -> (ints,bools)
