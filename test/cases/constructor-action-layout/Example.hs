{-# LANGUAGE BangPatterns, RankNTypes, ScopedTypeVariables #-}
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

-- A fresh first field, followed by a reused field in declaration order.
mixed :: Int -> Packet Int
mixed x = Packet { contents = x, stamp = 7 }

selectorField :: Int -> Maybe Int
selectorField x = Just (stamp (Packet x x))

signedSelectorField :: Int -> Maybe Int
signedSelectorField x = Just (stamp (Packet x x) :: Int)

unstamped :: Int -> Packet Int
unstamped x = Packet { contents = x }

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

data Batched = Batched Int Int

check :: Batched -> Int
check (Batched _ rear) = rear

queueField :: Int -> Int -> Int -> Maybe (Int, Int)
queueField x front rear = Just (x, check (Batched front rear))

readSiblings :: [Int] -> [Int] -> Int
readSiblings [x] (y : _) = x - y

siblingArguments :: Int -> Int -> Int
siblingArguments x y = readSiblings [x] [y]

absent :: a -> Maybe b
absent _ = Nothing

scopedField :: p -> Maybe (Maybe [Maybe Int])
scopedField x =
    let inner :: forall a. a -> Maybe (Maybe [Maybe Int])
        inner y = Just (Just [absent (y :: a) :: Maybe b, Nothing] :: forall b. Maybe [Maybe b])
    in inner x

peel :: Maybe Int -> Int
peel (Just x) = x
peel Nothing = 0

alternatingShort, alternatingLong :: Int -> Int
alternatingShort x = peel (Just (peel (Just x)))
alternatingLong x = peel (Just (peel (Just (peel (Just (peel (Just (peel (Just x)))))))))

firstItem :: [Int] -> Int
firstItem (v : _) = v
firstItem [] = 0

negateShort, negateLong, scalarShort, scalarLong :: Int -> Int
negateShort x = firstItem [-(firstItem [x])]
negateLong x = firstItem [-(firstItem [-(firstItem [x])])]
scalarShort x = firstItem [1 + firstItem [x]]
scalarLong x = firstItem [1 + firstItem [1 + firstItem [x]]]

bump :: Int -> Int
bump x = x + 1

functionalField :: [Int] -> [Int]
functionalField xs = case Just (bump . bump) of
    Just f -> let !ready = f in map ready xs
