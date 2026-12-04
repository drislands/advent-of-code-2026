{-# LANGUAGE LambdaCase #-}

module Two where

import Data.Map (Map)
import qualified Data.Map as Map

type Coord = (Int,Int)
data Spot = Tree | Empty
  deriving (Show,Eq)
type Forest = Map Coord Spot

solve :: String -> Int
solve s = 
    let f = mkForest s
    in  Map.foldlWithKey (go f) 0 f
    
  where
    go :: Forest -> Int -> Coord -> Spot -> Int
    go _ tot _ Empty = tot
    go f tot c Tree  = 
        let ts = findNextTrees f c
            n  = length $ filter (== True) $ map (checkForSquare f c) ts
        in tot + n

findNextTrees :: Forest -> Coord -> [Coord]
findNextTrees f (x,y) =
    map fst $ Map.toList $ Map.filterWithKey go f
  where
    go (x',y') v = 
        x' >= x && 
        y' > y  && 
        v == Tree

checkForSquare :: Forest -> Coord -> Coord -> Bool
checkForSquare f (x1,y1) (x2,y2) = 
    let deltaY = y2 - y1
        deltaX = x2 - x1
        x3 = x2 + deltaY
        y3 = y2 - deltaX
        x4 = x1 + deltaY
        y4 = y1 - deltaX
        mTrees = (Map.lookup (x3,y3) f,Map.lookup (x4,y4) f)
    in case mTrees of
        (Just Tree,Just Tree) -> True
        _ -> False

-- I reverse the X/Y so that when printed as a string it's
-- easier to confirm the list matches the input.
mkForest :: String -> Forest
mkForest s =
    let zipped = zip [0..] $ map (zip [0..]) $ lines s
    in  foldl outer Map.empty zipped
  where
    outer :: Forest -> (Int,[(Int,Char)]) -> Forest
    outer acc (x,row) = foldl inner acc row
      where 
        inner :: Forest -> (Int,Char) -> Forest
        inner acc' (y,c) = Map.insert (x,y) go acc'
          where
            go :: Spot
            go = case c of
              '#' -> Tree
              '.' -> Empty
              _ -> error $ "Got bad character: " <> [c]