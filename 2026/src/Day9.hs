module Day9 (solve) where

solve :: IO String -> IO ()
solve file = do
  lines <- lines <$> file
  print ""
