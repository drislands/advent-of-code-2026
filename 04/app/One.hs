module One where
import Data.Maybe (catMaybes)
import Data.Char (toUpper)

import Data.Set (Set)
import qualified Data.Set as Set

solve :: String -> Int
solve = sum . map solveLine . lines


solveLine :: String -> Int
solveLine s = 
    let input = lineToColors s
    in  broadly [] input input

broadly :: [Colors] -> Colors -> Colors -> Int
broadly _ [] _  = 0
broadly acc (c:rest) target = 
    let acc' = nextSequence acc c
    in  if any matches acc' then 1 else broadly acc' rest target + 1
  where
    matches :: Colors -> Bool
    matches as = 
        let n = length target
            attempt = take n $ concat $ repeat as
        in  attempt == target


nextSequence :: [Colors] -> Color -> [Colors]
nextSequence [] c = case c of
    Wild -> [[w] | w <- Set.toList colors]
    _   -> [[c]]
nextSequence acc c =
    let ts = case c of
         Wild -> Set.toList colors
         _   -> [c]
    in [ ac <> [t] | ac <- acc, t <- ts]


data Color = R | O | Y
           | G | B | V
           | Wild

type Colors = [Color]

instance Show Color where
    show Wild = "?"
    show R = "R"
    show O = "O"
    show Y = "Y"
    show G = "G"
    show B = "B"
    show V = "V"

-- custom equality means automatic wild matching!
instance Eq Color where
    R == R = True
    O == O = True
    Y == Y = True
    G == G = True
    B == B = True
    V == V = True
    Wild == _ = True
    _ == Wild = True
    _ == _ = False

instance Ord Color where
    Wild `compare` Wild = EQ
    Wild `compare` _    = LT
    _ `compare` Wild    = GT
    x `compare` y       = show x `compare` show y


-- Wild is not a color that can be printed.
colors :: Set Color
colors = Set.fromList [R,O,Y,G,B,V]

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