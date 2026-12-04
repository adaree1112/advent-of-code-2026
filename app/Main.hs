module Main where
import Day4

main :: IO ()
main = do
  x <- runTask1
  y <- runTask2
  print x
  print y