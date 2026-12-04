module Two where
import Data.Maybe (catMaybes)
import Data.Char (toUpper)

import Data.List.Split (chunksOf)
import Control.Monad (foldM)

solve :: String -> Int
solve = solveLine . concat . lines

solveLine :: String -> Int
solveLine s = 
    let input = lineToColors s
    in  correctly input 1

correctly :: Colors -> Int -> Int
correctly cs n
  | n == l    = n
  | otherwise = 
    let cs' = cs <> replicate (l `mod` n) Wild
        ch  = chunksOf n cs'
    in case foldM go (replicate n Wild) ch of
        Nothing -> correctly cs (n+1)
        _       -> n
  where
    l = length cs
    go :: Colors -> Colors -> Maybe Colors
    go acc row = traverse merge (zip acc row)

match :: Color -> Color -> Bool
match Wild _ = True
match _ Wild = True
match x y = x == y


merge :: (Color,Color) -> Maybe Color
merge (Wild,y) = Just y
merge (x,Wild) = Just x
merge (x,y)
  | x == y    = Just x
  | otherwise = Nothing

data Color = R | O | Y
           | G | B | V
           | Wild
  deriving (Eq,Ord)

type Colors = [Color]

instance Show Color where
    show Wild = "?"
    show R = "R"
    show O = "O"
    show Y = "Y"
    show G = "G"
    show B = "B"
    show V = "V"


charToColor :: Char -> Maybe Color
charToColor c = case toUpper c of
    'R' -> Just R
    'O' -> Just O
    'Y' -> Just Y
    'G' -> Just G
    'B' -> Just B
    'V' -> Just V
    '?' -> Just Wild
    _ -> Nothing

lineToColors :: String -> [Color]
lineToColors = catMaybes . map charToColor