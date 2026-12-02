{-# language MultilineStrings #-}
{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}
module Day2 where

import AoCPrelude
import Data.Function (on)-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput1 :: String
egInput1 = """obbvb"""
egInput2 :: String
egInput2 = """rybryb"""


------------
-- Task 1 --
------------

runTask1 :: IO Int
runTask1 = runDay 2 task1

-- >>> task1 egInput1
-- 16

order :: String
order = "roygbv"

colourIndex :: Char -> Int
colourIndex c = length (takeWhile (/= c) order)

distance :: Int -> Int -> Int
distance c t =
  case (t - c) `mod` 6 of
    0 -> 6
    d -> d

positions :: String -> [Int]
positions x = 0 : map colourIndex x


task1 :: String -> Int
task1 = sum
      . (zipWith distance <*> tail)
      . positions
------------
-- Task 2 --
------------

runTask2 :: IO Int
runTask2 = runDay 2 task2

-- >>> task2 egInput2
-- 32

colourOrder :: Char -> Char -> Ordering
colourOrder = flip compare `on` (distance 0 . colourIndex)

task2 :: String -> Int
task2 = task1 . sortBy colourOrder

