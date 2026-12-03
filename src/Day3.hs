{-# language MultilineStrings #-}
module Day3 where

import AoCPrelude

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """
#...#
.....
.....
.....
#...#
"""

egInput2 :: String
egInput2 = """
.#...
....#
.....
#....
...#.
"""

trees :: [String] -> [(Int,Int)]
trees grid = [(r,c)
             |(r,row) <- zip [1..] grid,
              (c,ch) <- zip [1..] row,
              ch == '#'
             ]

-- >>> trees (lines egInput2)
-- [(1,2),(2,5),(4,1),(5,4)]

------------
-- Task 1 --

------------

runTask1 :: IO Int
runTask1 = runDay 3 task1

-- >>> task1 egInput
-- 1


task1 :: String -> Int
task1 ipt
  = length
    [()
    |(r,c) <- ts,
     d <- [1 .. maxD],
     (r, c + d) `elem` ts,
     (r + d, c) `elem` ts,
     (r + d, c + d) `elem` ts
    ]
  where
    ts = trees grid
    grid = lines ipt
    rows = length grid
    cols = maximum (0 : map length grid)
    maxD = min rows cols - 1

------------
-- Task 2 --
------------

runTask2 :: IO Int
runTask2 = runDay 3 task2

-- >>> task2 egInput

task2 :: String -> Int
task2 ipt
  = length
    [()
    |(r1,c1) <- ts,
     (r2,c2) <- ts,
     (r1,c1) /= (r2,c2),
     (r2 - (c2 - c1), c2 + (r2 - r1)) `elem` ts,
     (r1 - (c2 - c1), c1 + (r2 - r1)) `elem` ts
    ]
    `div` 4
  where
    ts = trees grid
    grid = lines ipt

