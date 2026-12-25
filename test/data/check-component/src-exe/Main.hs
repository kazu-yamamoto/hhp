module Main where

import Data.Map ()

main :: IO ()
main = print (f True)

f :: Bool -> Int
f = \case
    True -> 1
    False -> 0
