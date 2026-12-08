{-# LANGUAGE BangPatterns #-}
module Day3 where

import Grid
import Data.List

tmap = ["#...#", ".....", ".....", ".....", "#...#"]

-- Get coordinates of all trees
-- For each tree, check against remaing trees for squares. 
-- If a square is found, remove found trees from remaining for that tree and continue checking

challenge :: [String] -> String
challenge content =
    let tmaps = map lines content
        results = zip (map countSquaresInMap tmaps) tmaps
        format = \(squares, tmap) -> "There are " ++ show squares ++ " squares in this map:\n" ++ unlines tmap
        outs = map format results
    in "==Day 3==\n" ++ concat outs

challengePt2 :: [String] -> String
challengePt2 content =
    let tmaps = map (fromNestedLists . lines) content
        tsInMaps = map countTreesInMap tmaps
        results = zip (map countSquares tsInMaps) tmaps
        format = \(squares, tmap) -> "There are " ++ show squares ++ " squares in this map:\n" ++ showGrid tmap
        outs = map format results
    in "==Day 3==\n" ++ concat outs

countTreesInMap :: Grid -> [Coord]
countTreesInMap grid = go (Just (0,0)) []
    where
        go :: Maybe Coord -> [Coord] -> [Coord]
        go index trees = 
            case index of
                Nothing -> reverse trees
                Just coord -> go (nextCoord grid coord) (if isCellTree grid coord then (coord : trees) else trees)

        isCellTree :: Grid -> Coord -> Bool
        isCellTree grid coord =
            case cell grid coord of
                Nothing -> False
                Just c -> c == '#'

countSquares :: [Coord] -> Int
countSquares = go 0
    where
        go :: Int -> [Coord] -> Int
        go !acc (_ : _ : _ : [])  = acc
        go !acc (c : cs) = go (accTreeSquares acc c cs) cs

accTreeSquares :: Int -> Coord -> [Coord] -> Int
accTreeSquares !acc p1 [] = acc
accTreeSquares !acc p1 (p2 : rest) = 
    let v1 = rotate CounterClock (vector p1 p2)
        v2 = rotate Clockwise (vector p1 p2)
        s1 = map (add v1) [p1, p2]
        s2 = map (add v2) [p1, p2]
    in if and (map (\r -> elem r rest) s1) || and (map (\r -> elem r rest) s2)
        then accTreeSquares (acc + 1) p1 rest 
        else accTreeSquares acc p1 rest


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
