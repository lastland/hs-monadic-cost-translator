{-# LANGUAGE CPP #-}
module StandaloneCPP where

#define IDENTITY(x) x

identity :: Int -> Int
identity x = IDENTITY(x)
