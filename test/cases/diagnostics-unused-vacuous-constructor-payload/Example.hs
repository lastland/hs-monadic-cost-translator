{-# LANGUAGE ScopedTypeVariables, NoPolyKinds #-}
module Example where

views :: Int -> Int
views n =
    let shared :: Maybe Int
        shared = Just (let bad = (\x -> x) n in n)
    in n
