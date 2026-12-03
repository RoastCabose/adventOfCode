module DayOne where
import Data.List

topThreeIds :: [Int] -> [Int]
topThreeIds list = take 3 (map (\(_, id) -> id) (reverse (sort (countAllIdValues list))))

bottomThreeIds :: [Int] -> [Int]
bottomThreeIds list = take 3 (map (\(_, id) -> id) (sort (countAllIdValues list)))

countAllIdValues :: [Int] -> [(Int,Int)]
countAllIdValues list = go (nub list) list
    where
        go :: [Int] -> [Int] -> [(Int,Int)]
        go uniqueIds idList =
            let counts = map (count idList) uniqueIds
            in zip counts uniqueIds

count :: [Int] -> Int -> Int
count list n = go 0 list
    where
        go :: Int -> [Int] -> Int
        go result l =
            if null l
            then result
            else if l !! 0 == n
                then go (result + 1) (drop 1 l)
                else go  result      (drop 1 l)