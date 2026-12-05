{-# LANGUAGE BangPatterns #-}
module Day1 where

import Data.List

topThreeIds :: [(Int,Int)] -> [Int]
topThreeIds = take 3 . map (\(_, id) -> id) . reverse . sort

bottomThreeIds :: [(Int,Int)] -> [Int]
bottomThreeIds = take 3 . map (\(_, id) -> id) . sort

countAllIdValues :: [Int] -> [(Int,Int)]
countAllIdValues list = 
    let uniqueIds = nub list
        counts    = map (count list) uniqueIds
    in zip counts uniqueIds

count :: [Int] -> Int -> Int
count list n = go 0 list
    where
        go :: Int -> [Int] -> Int
        go !acc [] = acc
        go !acc (x : xs)
            | x == n    = go (acc + 1) xs
            | otherwise = go  acc      xs

doChallenge :: [String] -> String
doChallenge (content : _) = 
    let ids = (map (read :: String -> Int) . lines) content
        topThree = (sort . topThreeIds . countAllIdValues) ids
        bottomThree = (reverse . sort . bottomThreeIds . countAllIdValues) ids
        title1 = "==Day 1==\n"
        title2 = "For these ids:\n" ++ show ids ++ "\n"
        topM = "Top three Ids: " ++ show topThree ++ " Multiplied together: " ++ show (product topThree) ++ "\n"
        bottomM = "Bottom three Ids: " ++ show bottomThree ++ " Multiplied together: " ++ show (product bottomThree)  ++ "\n"
    in title1 ++ title2 ++ topM ++ bottomM