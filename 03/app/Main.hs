module Main (main) where

import Two (solve)

main :: IO ()
main = do
    contents <- readFile "input.txt"
    let answer = solve contents
    print $ show answer
