module Main (main) where

import One (solve)

main :: IO ()
main = do
    contents <- readFile "input.txt"
    print $ solve contents
