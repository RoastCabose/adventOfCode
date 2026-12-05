module Main where

import Utils
import qualified Day1
import qualified Day2
import qualified Day3

main :: IO ()
main = do
    -- data1 <- readFiles (getFilePaths 1 Examples [])
    -- putStrLn (Day1.doChallenge data1)

    -- data2 <- readFiles (getFilePaths 2 Examples 0)
    -- putStrLn (Day2.doChallenge data2)

    data3 <- readFiles (getFilePaths 3 Examples [1..10])
    putStrLn (Day3.doChallenge data3)
