module Day2 (solve) where

import Data.List (elemIndex, sortOn)
import Data.Maybe (mapMaybe)

colour :: Char -> Maybe Int
colour = (`elemIndex` "roygbv")

step :: Int -> Int -> Int
step pos c = pos + 1 + (c - pos - 1) `mod` 6

rank :: Int -> Int
rank c = negate c `mod` 6

solve :: IO String -> IO ()
solve file = do
  prog <- mapMaybe colour <$> file
  print $ foldl step 0 prog
  print $ foldl step 0 $ sortOn rank prog
