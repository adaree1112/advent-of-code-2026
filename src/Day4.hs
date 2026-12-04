{-# language MultilineStrings #-}
{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}
module Day4 where

import AoCPrelude

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r"""


------------
-- Task 1 --
------------
-- :l DayN
-- runTask1
-- runTask2

runTask1 :: IO Int
runTask1 = runDay 4 task1

-- >>> task1 egInput

isEqual :: String -> String -> Bool
isEqual as bs = and [b == '?' || a==b | (a,b)<-zip as bs]

pattern :: Int -> String -> String
pattern n s = [head (known r ++ "r") | r <- [0 .. n - 1]]
  where
    known r = [c | (i, c) <- zip [0 ..] s, c /= '?', i `mod` n == r]

rowCost :: Int -> String -> Int
rowCost n s
 | isEqual (cycle (pattern n s))  s = n
 | otherwise = rowCost (n+1) s

task1 :: String -> Int
task1
  = sum. map (rowCost 1) .lines

------------
-- Task 2 --
------------

runTask2 :: IO Int
runTask2 = runDay 4 task2

-- >>> task2 egInput
-- 16

removeNewlines :: String -> String
removeNewlines = filter (/= '\n')

task2 :: String -> Int
task2
  = (rowCost 1) . removeNewlines


