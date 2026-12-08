module One where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set 

import Control.Monad (guard)
import Text.Read (readMaybe)
import Data.Maybe (catMaybes)


solve :: String -> Int
solve s = 
    let pairs = concat $ catMaybes $ map parse $ lines s
        grid  = foldl (flip (uncurry biconnect)) Map.empty pairs
        n     = floor $ ((sqrt $ fromIntegral $ Map.size grid) - 3) / 2
        corners = findCorners grid
        edges   = findEdges grid
    in case Set.toList $ fst $ findNextMiddles corners edges n grid of
        [x] -> x
        _   -> (-1)


-- parsing
parse :: String -> Maybe [(Int,Int)]
parse s = do
    let (from,to) = break (=='-') s
    tos <- mapM readMaybe $ words [if c==',' then ' 'else c | c <- to, c /= '-']
    guard $ not $ null tos
    from' <- readMaybe from
    pure $ zip (repeat from') tos


-- grid construction
type Lights = (Set Int)
type Grid = Map Int Lights

biconnect :: Int -> Int -> Grid -> Grid
biconnect x y g = connect x y $ connect y x g

connect :: Int -> Int -> Grid -> Grid
connect x y g = Map.alter f x g
  where
    f :: Maybe Lights -> Maybe Lights
    f Nothing   = Just $ Set.singleton y
    f (Just ys) = Just $ Set.insert y ys

findCorners :: Grid -> Lights
findCorners g = findLightsWithNConnections 2 g

findEdges :: Grid -> Lights
findEdges g = findLightsWithNConnections 3 g

findLightsWithNConnections :: Int -> Grid -> Lights 
findLightsWithNConnections n g = Map.keysSet $ Map.filter f g
  where
    f = (==n) . Set.size

gridFilter :: Lights -> Lights -> Int -> Lights -> Bool
gridFilter skip search x ys = any (`Set.member` search) ys &&
                             (not $ Set.member x $ skip <> search)

findMiddles :: Lights -> Lights -> Grid -> (Lights,Lights)
findMiddles skip search g =
    let good  = Map.keysSet $ Map.filterWithKey (gridFilter skip search) g
        skip' = skip <> search
    in (good,skip')

findNextMiddles :: Lights -> Lights -> Int -> Grid -> (Lights,Lights)
findNextMiddles skip search 0 g = findMiddles skip search g
findNextMiddles skip search d g =
    let (search',skip') = findNextMiddles skip search (d-1) g
    in  findMiddles skip' search' g