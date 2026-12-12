module Example where

work :: Num a => a -> a
work x = x + x

localDictionaries :: t -> (Int, (Int, Integer))
localDictionaries _ =
    let value :: Num a => a
        value = work 5
    in case (value :: Int) of y -> (value :: Int, (y, value :: Integer))
