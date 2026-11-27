{-# LANGUAGE RankNTypes, ScopedTypeVariables #-}
module Example where

data Nested a = End a | More (Nested a)

readNested :: Nested [Int] -> Int
readNested (More (End (x : _))) = x

sample :: Int
sample = readNested (More (End [7, 8, 9]))

shallow, deep, longList :: Int -> Nested [Int]
shallow x = More (End [x, x])
deep x = More (More (More (More (More (End [x, x])))))
longList x = More (End [x, x, x, x, x, x])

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

tagged :: Int -> a -> (Int, a)
tagged tag value = (tag, value)

computedField :: Num a => a -> (a, (Int, a))
computedField x = (x + 1, tagged 7 (x + x))

readSiblings :: [Int] -> [Int] -> Int
readSiblings [x] (y : _) = x - y

siblingArguments :: Int -> Int -> Int
siblingArguments x y = readSiblings [x] [y]

scopedField :: forall p. p -> Maybe (Maybe [Maybe p])
scopedField _ = Just (Just [Nothing :: Maybe a, Nothing] :: forall a. Maybe [Maybe a])
