module Day10 (solve) where

solve :: IO String -> IO ()
solve file = do
  lines <- lines <$> file
  print ""
