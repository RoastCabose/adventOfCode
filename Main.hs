module Main where

import Utils
import qualified Day1
import qualified Day2
import qualified Day3

main :: IO ()
main = do
    -- input <- readFiles (getFilePaths 1 Examples [])
    -- putStrLn (Day1.doChallenge input)

    -- input <- readFiles (getFilePaths 2 Examples 0)
    -- putStrLn (Day2.doChallenge input)

    input <- readFiles (getFilePaths 3 Examples [1..10])
    putStrLn (Day3.challenge input)

    input <- readFiles (getFilePaths 3 Examples [11..18])
    putStrLn (Day3.challengePt2 input)

    input <- readFiles (getFilePaths 3 Input [])
    putStrLn (Day3.challengePt2 input)