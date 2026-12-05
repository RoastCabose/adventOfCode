module Day2 where

import Data.List
import qualified Data.List.NonEmpty as NE
import Data.List.NonEmpty (NonEmpty(..))

infPath :: String
infPath = cycle "roygbv"

travelDistance :: String -> Int
travelDistance pattern = go 0 pattern
    where
        go :: Int -> String -> Int
        go index []         = index
        go index (x : xs)   = go (moveAlongPath index x) xs

moveAlongPath :: Int -> Char -> Int
moveAlongPath start destChar = go start
    where
        go :: Int -> Int
        go index =
            if infPath !! (index + 1) == destChar
            then index + 1
            else go (index + 1)

optimizeSteps :: String -> String
optimizeSteps steps = go 0 [] steps
    where
        go :: Int -> String -> String -> String
        go _ optimizedSteps [] = reverse optimizedSteps
        go index optimizedSteps (x : xs) =
            let possibleSteps        = NE.nub (x :| xs)
                stepLengths          = NE.zip (NE.map (moveAlongPath index) possibleSteps) possibleSteps
                (newIndex, bestStep) = (NE.head.NE.reverse.NE.sort) stepLengths
            in go newIndex (bestStep : optimizedSteps) (delete bestStep (x : xs))

doChallenge :: [String] -> String
doChallenge (content : _) =
    let programs = lines content
        distances = map travelDistance programs
        optDistances = map (travelDistance . optimizeSteps) programs
    in "==Day 2==\n" ++ (unlines (resultToStrings programs distances optDistances))
    where
        resultToStrings :: [String] -> [Int] -> [Int] -> [String]
        resultToStrings prog dis optDis = go [] prog dis optDis
            where
                go :: [String] -> [String] -> [Int] -> [Int] -> [String]
                go out [] [] [] = reverse out
                go out (p: ps) (d: ds) (o: os) = 
                    let l = "Program: " ++ p ++ " Distance: " ++ show d ++ " Optimized Distance: " ++ show o
                    in go (l : out) ps ds os