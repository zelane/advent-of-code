module Lib
  ( -- * Lists
    takeWhileInc,
    countUntil,
    zipX,
    zipPair,

    -- * Parsing
    parseInts,

    -- * Grids and points
    V2 (..),
    Point,
    Grid,
    parseGrid,
    gridBounds,
    findAll,
    up,
    down,
    left,
    right,
    dirs4,
    dirs8,
    neighbours4,
    neighbours8,
    turnRight,
    turnLeft,
    manhattan,
    taxi,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Linear.V2 (V2 (..))
import Text.Regex.TDFA (getAllTextMatches, (=~))

takeWhileInc :: (a -> Bool) -> [a] -> [a]
takeWhileInc _ [] = []
takeWhileInc f (x : xs) = if f x then x : takeWhileInc f xs else [x]

countUntil :: (a -> Bool) -> [a] -> Int
countUntil _ [] = 0
countUntil f (x : xs) = if f x then 1 + countUntil f xs else 1

zipX :: [[a]] -> [[a]]
zipX xs = if null $ head xs then [] else [head <$> xs] <> zipX (drop 1 <$> xs)

zipPair :: (a -> a -> a) -> (a, a) -> (a, a) -> (a, a)
zipPair f (a, b) (c, d) = (f a c, f b d)

parseInts :: String -> [Int]
parseInts s = if null matches then [] else read <$> matches
  where
    matches = getAllTextMatches (s =~ ("(-?[0-9]+)" :: String))

taxi :: Num a => (a, a) -> (a, a) -> a
taxi (x1, y1) (x2, y2) = abs (y2 - y1) + abs (x2 - x1)

-- Grids ---------------------------------------------------------------------
-- Points are V2 x y, with y increasing downwards (row index), so `up` is V2 0 (-1).
-- V2 has a Num instance: `p + right`, `p - q`, `3 * up` all work.

type Point = V2 Int

type Grid = Map Point Char

-- | Parse a block of text into a grid keyed by V2 x y.
parseGrid :: String -> Grid
parseGrid input =
  M.fromList
    [ (V2 x y, c)
    | (y, row) <- zip [0 ..] (lines input),
      (x, c) <- zip [0 ..] row
    ]

-- | Top-left and bottom-right corners of a non-empty grid.
gridBounds :: Map Point a -> (Point, Point)
gridBounds g = (minimum ks, maximum ks)
  where
    ks = M.keys g

-- | All positions holding the given value.
findAll :: (Eq a) => a -> Map Point a -> [Point]
findAll v = M.keys . M.filter (== v)

up, down, left, right :: Point
up = V2 0 (-1)
down = V2 0 1
left = V2 (-1) 0
right = V2 1 0

dirs4 :: [Point]
dirs4 = [up, right, down, left]

dirs8 :: [Point]
dirs8 = [V2 dx dy | dx <- [-1 .. 1], dy <- [-1 .. 1], (dx, dy) /= (0, 0)]

neighbours4 :: Point -> [Point]
neighbours4 p = (p +) <$> dirs4

neighbours8 :: Point -> [Point]
neighbours8 p = (p +) <$> dirs8

-- | Rotate a direction 90 degrees clockwise (on screen, with y pointing down).
turnRight :: Point -> Point
turnRight (V2 x y) = V2 (-y) x

-- | Rotate a direction 90 degrees anticlockwise (on screen, with y pointing down).
turnLeft :: Point -> Point
turnLeft (V2 x y) = V2 y (-x)

manhattan :: Point -> Point -> Int
manhattan a b = sum (abs (a - b))
