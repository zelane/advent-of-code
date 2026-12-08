module Day1 (solve) where
import Data.List (groupBy, sortBy, sort)
import Data.Ord (comparing, Down (Down))

solve :: IO String -> IO ()
solve file = do
  lines <- lines <$> file
  let nums = read <$> lines :: [Int]
  let sorted = sortBy (comparing $ Down . length) . groupBy (==) $ sort nums
  print $ product $ head <$> take 3 sorted
  print $ product $ head <$> (take 3 $ reverse sorted)
