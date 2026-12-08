module Main where

import Day1 (solve)
import Day10 (solve)
import Day2 (solve)
import Day3 (solve)
import Day4 (solve)
import Day5 (solve)
import Day6 (solve)
import Day7 (solve)
import Day8 (solve)
import Day9 (solve)
import System.Environment (getArgs)

solveDay :: String -> Bool -> IO ()
solveDay day test = do
  let input = readFile $ "input/" ++ day ++ if test then "t.txt" else ".txt"
  solvers !! (read day - 1) $ input
  where
    solvers =
      [ Day1.solve,
        Day2.solve,
        Day3.solve,
        Day4.solve,
        Day5.solve,
        Day6.solve,
        Day7.solve,
        Day8.solve,
        Day9.solve,
        Day10.solve
      ]

main :: IO ()
main = do
  args <- getArgs
  let day = head args
  let test = length args > 1
  solveDay day test
