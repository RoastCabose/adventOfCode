module Grid where

import Data.List

type Coord = (Int, Int)
type Vector = (Int, Int)

data Grid = MkGrid
    {   gridLength :: Int
    ,   gridLists  :: [String]
    }

data Direction
    = CounterClock
    | Clockwise

cell :: Grid -> Coord -> Maybe Char
cell (MkGrid _ lists) (x, y) = lists !? y >>= \list -> list !? x

cellUnsafe :: Grid -> Coord -> Char
cellUnsafe (MkGrid _ lists) (x, y) = (lists !! y) !! x

nextCoord :: Grid -> Coord -> Maybe Coord
nextCoord (MkGrid gLength  _) (x, y)
    | x < 0 || y < 0 = Nothing
    | x == gLength - 1 && y == gLength - 1 = Nothing
    | x == gLength - 1 && y < gLength = Just (0, y + 1)
    | y < gLength = Just (x + 1, y)

fromNestedLists :: [String] -> Grid
fromNestedLists ls = MkGrid (length ls) ls

showGrid :: Grid -> String
showGrid (MkGrid _ lists) = unlines lists

-- distance :: Coord -> Coord -> Double
-- distance (ix1, iy1) (ix2, iy2) = 
--     let (x1, y1) = (fromIntegral ix1, fromIntegral iy1)
--         (x2, y2) = (fromIntegral ix2, fromIntegral iy2)
--     in sqrt ((x2 - x1)^2 + (y2 - y1)^2)

vector :: Coord -> Coord -> Vector
vector (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

-- rotateOrth :: Double -> Vector -> Vector
-- rotateOrth angle (x, y) = 
--     let x1 = x * (cos angle) - y * (sin angle)
--         y1 = x * (sin angle) + y * (cos angle)
--     in (x1, y1)

rotate :: Direction -> Vector -> Vector
rotate CounterClock (x, y) = (-y, x)
rotate Clockwise (x, y) = (y, -x)

add :: Coord -> Vector -> Coord
add (x, y) (dx, dy) = (x + dx, y + dy)