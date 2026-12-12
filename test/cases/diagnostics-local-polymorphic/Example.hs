module Example where

empty :: a -> [b]
empty _ = []

localPolymorphic :: t -> ([Int], [Bool])
localPolymorphic x = let values = empty x in
    case (values :: [Int]) of
        ints -> case (values :: [Bool]) of bools -> (ints, bools)
