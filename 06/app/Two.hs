module Two where

import Prelude hiding (last)

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set 

import Control.Monad (guard,when,filterM)
import Text.Read (readMaybe)
import Data.Maybe (catMaybes)

import Data.List (uncons)
import Data.Bifunctor 

import Control.Monad.State
import Control.Monad.Reader


solve :: String -> Int
solve s = 
    let grid   = toGrid s
        middle = middleOfGrid grid
    in undefined


-- Part 1 functions

toGrid :: String -> Grid
toGrid = foldl (flip (uncurry biconnect)) Map.empty . 
         concat . catMaybes . map parse . lines

middleOfGrid :: Grid -> Int
middleOfGrid g =
    let depth = floor $ ((sqrt $ fromIntegral $ Map.size g) - 3) / 2
        corners = findCorners g
        edges   = findEdges g
    in case Set.toList $ fst $ findNextMiddles corners edges depth g of
        [x] -> x
        _   -> (-1)

-- Part 2!
type Coord = (Int,Int)
type GridMap = Map Coord Int

type GridMonad a = StateT (Lights,GridMap) (Reader Grid) a

runGM :: Grid -> Lights -> GridMap -> GridMonad () -> GridMap
runGM g l gm action = (snd . snd) $ (flip runReader) g $ runStateT action (l,gm)

gridToMap :: Grid -> GridMap
gridToMap g = 
    let corners = findCorners g
        start   = head $ Set.toList corners
        
    in undefined

something :: Grid -> Maybe GridMap
something g = do
    let corners = findCorners g
        edges   = findEdges g
    (start,corners') <- uncons $ Set.toList corners
    lights <- Map.lookup start g
    case Set.toList lights of
        [e1,e2] -> do
            let gm = Map.insert (0,1) e1 $ Map.singleton (0,0) start
                gm' = runGM g (Set.fromList [start,e1]) gm $ do
                    walkRow e1 True 
                    walkNewRow 1 e2
                    -- modify (second (Map.insert (1,0) e2)) 
                    -- modify (first (Set.insert e2)) 
                    -- walkRow e2 False
            pure gm'

        _ -> error $ "The corner at " <> show start <> " has a weird " <>
            "number of lights: " <> show lights

walkNewRow :: Int -> Int -> GridMonad ()
walkNewRow newX current = do
    (l,gm) <- get
    g <- ask
    expectCorner <- hasAtMostNNeighbors current 2
    let gm' = Map.insert (newX,0) current gm
        l'  = Set.insert current l
    put (l',gm')
    nexts <- filterM hasTwoSeenNeighbors $ Set.toList $ Set.difference (getLights current g) l
    case nexts of
        [next] -> do
            walkRow next expectCorner
            (l'',_) <- get
            let afters = getLights next g `Set.difference` l''
            case Set.toList afters of
                [after] -> do
                    walkNewRow (newX+1) after
                [] -> pure ()
                oops -> error $ concat [ "Bad number of next lights for "
                                    , show next
                                    , ": "
                                    , show oops
                               ]
        oops -> error $ concat [ "Bad number of next lights for "
                               , show current
                               , ": "
                               , show oops
                               ]

walkRow :: Int -> Bool -> GridMonad ()
walkRow previous expectCorner = do
    (l,gm) <- get
    g <- ask
    let (x,y) = getMaxCoords gm
        nextC = (x,y+1)
        (es,hs) = if expectCorner then (2,3) else (3,4)
    pls'  <- filterM ((flip hasAtMostNNeighbors) hs) $ Set.toList $ getLights previous g
    pls'' <- if not expectCorner then filterM hasTwoSeenNeighbors pls' else pure pls'
    let pls = Set.fromList pls''
    case Set.toList $ Set.difference pls l of
        [next] -> do
            let gm' = Map.insert nextC next gm
                l'  = Set.insert next l
            put (l',gm')
            done <- hasAtMostNNeighbors next es
            when (not done) $ walkRow next expectCorner
        oops -> error $ concat [ "Bad number of differences for "
                            , show previous
                            , ": "
                            , show oops
                            , " ; GM: "
                            , show gm
                            ]

getMaxCoords :: GridMap -> Coord
getMaxCoords = fst . Map.findMax

hasAtMostNNeighbors :: Int -> Int -> GridMonad Bool
hasAtMostNNeighbors x n = do
    g <- ask
    pure $ Set.size (getLights x g) <= n

hasTwoSeenNeighbors :: Int -> GridMonad Bool
hasTwoSeenNeighbors x = do
    (l,_) <- get
    g <- ask
    pure $ Set.size (Set.intersection l $ getLights x g) == 2

getLights :: Int -> Grid -> Lights
getLights n g = case Map.lookup n g of
    Just ls -> ls
    Nothing -> Set.empty

ask' :: GridMonad Grid
ask' = lift ask

setWithOnly :: Lights -> Lights -> Lights -> Lights
setWithOnly with without ns =
    Set.intersection with ns `Set.difference` without
    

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