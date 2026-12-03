module Day2 where

import Data.List
import qualified Data.List.NonEmpty as NE
import Data.List.NonEmpty (NonEmpty(..))

infPath :: String
infPath = cycle "roygbv"

travelDistances :: String -> Int
travelDistances pattern = go 0 pattern
    where
        go :: Int -> String -> Int
        go index pattern =
            case (uncons pattern) of
                Just (dest, remains) -> go (moveAlongPath index dest) remains
                Nothing -> index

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
        go index optimizedSteps remainingSteps =
            case (uncons remainingSteps) of
                Nothing -> reverse optimizedSteps
                Just(frst, rest) -> 
                    let nonEmptySteps = frst :| rest
                        possibleSteps = NE.nub nonEmptySteps
                        stepLengths = NE.zip (NE.map (moveAlongPath index) possibleSteps) possibleSteps
                        (newIndex, beststep) = NE.head (NE.reverse (NE.sort stepLengths))
                    in go newIndex (beststep : optimizedSteps) (delete beststep remainingSteps)