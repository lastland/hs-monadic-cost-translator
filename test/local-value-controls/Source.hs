{-# LANGUAGE ScopedTypeVariables, BangPatterns #-}
module LocalValueOrigin where

work :: Int -> Int
work input = input + input + 1

keep :: a -> a
keep input = input

add :: Num a => a -> a -> a
add left right = left + right

monoBottom :: forall a. a -> a
monoBottom input =
    let unused :: a
        unused = error "must stay lazy"
    in if True || undefined then input else unused

monoUndefined :: Int -> Int
monoUndefined input =
    let unused :: Int
        unused = undefined
    in input

capturedNum :: forall a. Num a => a -> (a, a)
capturedNum input =
    let saved :: a
        saved = add input input
    in (saved, saved)

aliasPair :: Int -> (Int, Int)
aliasPair input =
    let saved = work (input + 1)
        alias = saved
    in (saved, alias)

arbitraryCallCase :: Int -> (Int, Int)
arbitraryCallCase input =
    let saved = case work (input + 1) of value -> keep (work value)
    in (saved, saved)

strictPair :: Int -> (Int, Int)
strictPair input =
    let !saved = work input
    in (saved, saved)

strictBottom :: Int -> Int
strictBottom _ =
    let unused :: Int
        !unused = error "strict local must be forced"
    in 0

namedZero :: (Int, Int)
namedZero = (saved, saved)
    where
        saved :: Int
        saved = work 3

namedPair :: Int -> (Int, Int)
namedPair input =
    let choose :: a -> a
        choose value = value
        combine :: Num a => a -> a -> a
        combine left right = left + right
        saved = combine (work input) (choose input)
    in (saved, saved)

namedTwo :: Int -> Int -> (Int, Int)
namedTwo left right =
    let step x y = work (x + y)
        saved = step left right
    in (saved, saved)

namedThree :: Int -> Int -> Int -> (Int, Int)
namedThree first second third =
    let combine x y z = x + y + z
        saved = combine (work first) second third
    in (saved, saved)

scopedNamed :: forall a. a -> (a, a)
scopedNamed input = produce input
    where
        produce :: forall a. a -> (a, a)
        produce value =
            let saved :: a
                saved = keep value
            in (saved, saved)

topEmpty :: [a]
topEmpty = []

topMaybe :: Maybe a
topMaybe = Nothing

topNumeric :: Num a => a
topNumeric = 1 + 2

topFractional :: Fractional a => a
topFractional = 1 / 2
