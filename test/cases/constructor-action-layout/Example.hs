{-# LANGUAGE ScopedTypeVariables #-}
module Example where

data Nested a = End a | More (Nested a)

readNested :: Nested [Int] -> Int
readNested (More (End (x : _))) = x

sample :: Int
sample = readNested (More (End [7, 8, 9]))

shallow, deep :: Int -> Nested [Int]
shallow x = More (End [x, x])
deep x = More (More (More (More (More (End [x, x])))))

data Packet a = Packet { stamp :: Int, contents :: a }

bad :: a -> a
bad _ = error "demanded first cell"

branch :: forall a. Maybe a -> a -> Packet (Int, [a])
branch arg0 build1 = case arg0 of
    Nothing -> Packet { stamp = 13, contents = (14, [bad build1, build1]) }
    Just build1 -> Packet
        { contents = (11, bad build1 : [build1, build1] :: [a])
        , stamp = 12
        }
