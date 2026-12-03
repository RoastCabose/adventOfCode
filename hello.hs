module Hello where

increase :: Integer -> Integer
increase x = x + 1

headOrDefault :: Int -> [Int] -> Int
headOrDefault def list =
    if null list
    then def
    else head list
