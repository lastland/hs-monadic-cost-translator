module Lists where

import Prelude hiding (repeat, replicate, take)

bump x = x + 1

mapped xs = map bump xs

add x y = x + y

folded xs = foldr add 0 xs

summedFromLeft x = foldl add 0 [x, x]

zipped x = head (zipWith add (x : undefined) (x : undefined))

always x = True

filtered x = head (filter always (x : undefined))

stream n = n : stream (n + 1)

second (_ : x : _) = x

observe n = second (stream n)

rest n = head (tail (stream n))

repeat :: a -> [a]
repeat x = x : repeat x

take :: Int -> [a] -> [a]
take n _ | n <= 0 = []
take _ [] = []
take n (x : xs) = x : take (n - 1) xs

replicate :: Int -> a -> [a]
replicate n x = take n (repeat x)

append :: [a] -> [a] -> [a]
append [] ys = ys
append (x : xs) ys = x : append xs ys

reverseAcc :: [a] -> [a]
reverseAcc xs = rev xs []
  where
    rev [] acc = acc
    rev (y : ys) acc = rev ys (y : acc)

reverseNaive :: [a] -> [a]
reverseNaive [] = []
reverseNaive (x : xs) = append (reverseNaive xs) [x]

concatRight, concatLeft :: [[a]] -> [a]
concatRight xss = foldr append [] xss
concatLeft xss = foldl append [] xss

mapBumpUnfused, mapBumpFused :: Num a => [a] -> [a]
mapBumpUnfused xs = map bump (map bump xs)
mapBumpFused xs = map (bump . bump) xs

singleton :: a -> [a]
singleton x = [x]

concatMapSingleton, concatOfMapSingleton :: [a] -> [a]
concatMapSingleton xs = concatMap singleton xs
concatOfMapSingleton xs = concatRight (map singleton xs)
