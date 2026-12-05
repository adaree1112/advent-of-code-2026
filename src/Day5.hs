{-# language MultilineStrings #-}
module Day5 where

import AoCPrelude
import Data.Char (intToDigit)
import Numeric (showOct)

-------------
-- Parsing --
-------------

-- MultilineStrings extension, requires GHC 9.12.1 or above
egInput :: String
egInput = """[9] [*9] [/2] [1->9] [oct] [bksp]"""


------------
-- Task 1 --
------------
-- :l DayN
-- runTask1
-- runTask2
data Button
  = Append Int        -- [A]
  | Mul Int           -- [*A]
  | Div Int           -- [/A]
  | Replace Int Int   -- [A->B]
  | Oct               -- [oct]
  | Bksp              -- [bksp]
  deriving (Show, Eq)

button :: Parser Button
button = char '[' *> body <* char ']'
  where
    body = choice
      [ Mul <$> (char '*' *> int)
      , Div <$> (char '/' *> int)
      , Oct  <$ string "oct"
      , Bksp <$ string "bksp"
      , numeric
      ]

    numeric = do
      a <- int
      (Replace a <$> (string "->" *> int)) <|> pure (Append a)

buttonP :: Parser [Button]
buttonP = manyIgnoreWhitespace button <* eof

-- >>>
-- 423



runTask1 :: IO Int
runTask1 = runDay 5 task1

-- >>> task1 egInput
-- 4268

doTask :: Button -> Int -> Int
doTask (Append a) n = n*10 + a
doTask (Mul a) n = n * a
doTask (Div a) n = n `div` a
doTask (Replace a b) n = read [if x == intToDigit a then intToDigit b else x | x<-show n]
doTask (Oct) n = read (showOct n "")
doTask (Bksp) n = n `div` 10

reachable :: [Button] -> [Int]
reachable bs = nub (concat (applyNScan 3 step [0]))
  where
    step ns = nub [doTask b n | n <- ns, b <- bs]


task1 :: String -> Int
task1
  = sum . reachable . parseInput buttonP

------------
-- Task 2 --
------------

runTask2 :: IO Int
runTask2 = runDay 5 task2

-- >>> task2 egInput
-- 35332647

allReachable :: [Button] -> [Int]
allReachable bs = go [0] [0]
  where
    go visited []       = visited
    go visited frontier = go (visited ++ new) new
      where
        new = nub [ m
                  | n <- frontier
                  , b <- bs
                  , let m = doCheckTask b n
                  , m `notElem` visited
                  ]

doCheckTask :: Button -> Int -> Int
doCheckTask b n
  | r > 9999 = n
  | otherwise = r
    where r = doTask b n

task2 :: String -> Int
task2
  = sum . allReachable . parseInput buttonP


