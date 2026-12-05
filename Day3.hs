{-# LANGUAGE BangPatterns #-}
module Day3 where

import Data.List

tmap = ["#...#", ".....", ".....", ".....", "#...#"]

-- Get coordinates of all trees
-- For each tree, check against remaing trees for squares. 
-- If a square is found, remove found trees from remaining for that tree and continue checking

doChallenge :: [String] -> String
doChallenge content =
    let tmaps = map lines content
        results = zip (map countSquaresInMap tmaps) tmaps
        format = \(squares, tmap) -> "There are " ++ show squares ++ " squares in this map:\n" ++ unlines tmap
        outs = map format results
    in "==Day 3==\n" ++ concat outs

countSquaresInMap :: [String] -> Int
countSquaresInMap tmap = go 0 tmap
    where
        go :: Int -> [String] -> Int
        go !acc (_ : []) = acc
        go !acc (l : ls) = 
            if elem '#' l
            then go (acc + findSquares l ls) ls
            else go acc ls

findSquares :: String -> [String] -> Int
findSquares l ls = go 0 l 0
    where
        go :: Int -> String -> Int -> Int
        go !acc (_ : []) _ = acc
        go !acc (c : cs) !i
            | c == '.' = go acc cs (i + 1)
            | c == '#' =
                case maybeSquare cs of
                    Just ms -> go (acc + (checkForSquares ms ls i)) cs (i + 1)
                    Nothing -> acc

maybeSquare :: String -> Maybe [Int]
maybeSquare = go 0 []
    where
        go :: Int -> [Int] -> String -> Maybe [Int]
        go _ [] [] = Nothing
        go _ distances [] = Just (reverse distances)
        go !acc distances ('.' : cs) = go (acc + 1) distances cs
        go !acc distances ('#' : cs) = go (acc + 1) ((acc + 1) : distances) cs

checkForSquares :: [Int] -> [String] -> Int -> Int
checkForSquares sideLengths remaingRows i = go 0 sideLengths
    where
        go :: Int -> [Int] -> Int
        go !acc [] = acc
        go !acc (l : rl) = do
            case remaingRows !? (l - 1) of
                Nothing -> go acc rl
                Just row -> if (row !! i) == '#' && (row !! (i + l)) == '#'
                    then go (acc + 1) rl
                    else go acc rl
