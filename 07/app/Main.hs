module Main (main) where

import One

main :: IO ()
main = do
  contents <- readFile "input.txt"
  print $ solve contents
