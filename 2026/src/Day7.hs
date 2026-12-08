module Day7 (solve) where

solve :: IO String -> IO ()
solve file = do
  lines <- lines <$> file
  print ""
