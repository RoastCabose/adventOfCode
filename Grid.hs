module Grid where

import Data.List

data Grid a = MkGrid
    {   gridLength :: Int
    ,   gridLists  :: [[a]]
    }

cell :: (Int, Int) -> Grid a -> Maybe a
cell (x, y) (MkGrid _ lists) = lists !? y >>= \list -> list !? x