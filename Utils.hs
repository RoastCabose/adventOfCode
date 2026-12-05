module Utils where

data InputData
    = Input
    | Examples

getFilePaths :: Int -> InputData -> [Int] -> [FilePath]
getFilePaths d Input _ = ["day" ++ show d ++ "/input.txt"]
getFilePaths d Examples [] = ["day" ++ show d ++ "/example.txt"]
getFilePaths d Examples n = go (reverse n) []
    where 
        go :: [Int] -> [String] -> [String]
        go [] examples = examples
        go (ex : exs) examples = go exs (("day" ++ show d ++ "/example" ++ show ex ++ ".txt") : examples)

readFiles :: [FilePath] -> IO [String]
readFiles = mapM readFile