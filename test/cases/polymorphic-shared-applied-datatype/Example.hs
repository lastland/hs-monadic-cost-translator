{-# LANGUAGE ScopedTypeVariables #-}
module Example where

data Packet a = Packet Int (Maybe a)

keep :: a -> a
keep x = x

work :: Int -> Int
work n = n + n

views :: forall t. t -> Int -> (Packet Int, Packet Bool)
views _ n =
    let shared :: forall a. Packet a
        shared = keep (Packet (work n) Nothing)
    in (shared, shared)

fieldViews :: Bool -> Int -> (Packet Int, Packet Bool)
fieldViews flag n =
    let shared :: forall a. Packet a
        shared = if flag then Packet n (keep Nothing)
                 else Packet n (keep (keep Nothing))
    in (shared, shared)
