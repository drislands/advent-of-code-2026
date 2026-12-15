{-# LANGUAGE OverloadedLists #-}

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


solve :: String -> Coord
solve s = 
    let grid   = toGrid s
    in  case gridToMap grid of
        Just gm -> 
            let (ox,oy) = getCoordsOf 1 gm
                anchor@((ax,ay),_) =   ((47,30),1)
                (dx,dy) = (ax-ox,ay-oy)
                others = [ ((29,59),2)
                         , ((56,35),3)
                         ] :: [(Coord,Int)]
                goal   = 2026
                gm'    = translate (+dx) (+dy) gm
                flipV  = flipVertical ay
                flipH  = flipHorizontal ax
                rot8   = rotate (fst anchor)

                attempts = [ replicate r rot8 <> replicate v flipV <> replicate h flipH
                           | r <- [0..3]
                           , v <- [0..1]
                           , h <- [0..1]
                           ]
            in  case filter (match others) $ map (`applyTo` gm') attempts of
                (gm'':_) -> case Map.filter (==goal) gm'' of
                    [c] -> fst c
                    oops -> error $ "Weird map: " <> show oops
                oops -> error $ "weird map count: " <> show (length oops)
        Nothing -> error "Couldn't make gridmap!"
match :: [(Coord,Int)] -> GridMap -> Bool
match [] _ = True
match ((c,n):rest) gm = case Map.lookup c gm of
    Just n' | n' == n -> match rest gm
    _ -> False
applyTo :: [GridMap -> GridMap] -> GridMap -> GridMap
applyTo [] gm = gm
applyTo (f:fs) gm = 
    let gm' = f gm
    in  applyTo fs gm'
getCoordsOf :: Int -> GridMap -> Coord
getCoordsOf n gm = case Map.filter (==n) gm of
    [(c,_)] -> c
    _ -> error $ "There's no " <> show n <> ", or there's too many!"



-- Part 1 functions

toGrid :: String -> Grid
toGrid = foldl (flip (uncurry biconnect)) Map.empty . 
         concat . catMaybes . map parse . lines

middleOfGrid :: Grid -> Int
middleOfGrid g =
    let depth = floor $ ((sqrt $ fromIntegral $ Map.size g) - 3) / 2
        corners = findCorners g
        edges   = findEdges g
    in case fst $ findNextMiddles corners edges depth g of
        [x] -> x
        _   -> (-1)

-- Part 2!
type Coord = (Int,Int)
type GridMap = Map Coord Int

type GridMonad a = StateT (Lights,GridMap) (Reader Grid) a

runGM :: Grid -> Lights -> GridMap -> GridMonad () -> GridMap
runGM g l gm action = (snd . snd) $ (flip runReader) g $ runStateT action (l,gm)

gridToMap :: Grid -> Maybe GridMap
gridToMap g = do
    let corners = findCorners g
    (start,_) <- uncons $ Set.toList corners
    lights <- Map.lookup start g
    case lights of
        [e1,e2] -> do
            let gm = Map.insert (0,1) e1 $ Map.singleton (0,0) start
                gm' = runGM g (Set.fromList [start,e1]) gm $ do
                    walkRow e1 True 
                    walkNewRow 1 e2
            pure gm'

        _ -> error $ "The corner at " <> show start <> " has a weird " <>
            "number of lights: " <> show lights

walkNewRow :: Int -> Int -> GridMonad ()
walkNewRow newX current = do
    (l,gm) <- get
    g <- ask
    expectCorner <- hasAtMostNNeighbors 2 current
    let gm' = Map.insert (newX,0) current gm
        l'  = Set.insert current l
    put (l',gm')
    walkRow current expectCorner
    (l'',_) <- get
    nexts <- filterM (fmap not . hasTwoSeenNeighbors) $ Set.toList $ Set.difference (getLights current g) l''
    case nexts of
        [next] -> walkNewRow (newX+1) next
        []     -> pure ()
        _      -> error $ concat $ oops nexts l'
  where
    -- the error message is ambiguous otherwise
    oops :: [Int] -> Lights -> [String]
    oops nexts l = [ "Bad number of next lights for "
                               , show current
                               , ": "
                               , show nexts
                               , " : lights : "
                               , show l
                               ]

walkRow :: Int -> Bool -> GridMonad ()
walkRow previous expectCorner = do
    (l,gm) <- get
    g <- ask
    let (endSides,hnf) = if expectCorner 
            then (2,hasAtMostNNeighbors 3) 
            else (3,hasTwoSeenNeighbors)
        unseen   = Set.difference (getLights previous g) l
    ls <- filterM hnf $ Set.toList unseen
    case ls of
        [next] -> do 
            markLightSeen next
            done <- hasAtMostNNeighbors endSides next
            when (not done) $ walkRow next expectCorner
        _ -> error $ concat $ oops ls gm
  where
    oops :: [Int] -> GridMap -> [String]
    oops ls gm = [ "Bad number of differences for "
                            , show previous
                            , ": "
                            , show ls
                            , " ; GM: "
                            , show gm
                            ]

markLightSeen :: Int -> GridMonad()
markLightSeen n = do
    (l,gm) <- get
    let nextC = second (+1) $ getMaxCoords gm
        gm' = Map.insert nextC n gm
        l'  = Set.insert n l
    put (l',gm')

getMaxCoords :: GridMap -> Coord
getMaxCoords = fst . Map.findMax

hasAtMostNNeighbors :: Int -> Int -> GridMonad Bool
hasAtMostNNeighbors n x = do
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

-- map transformation
rotate :: Coord -> GridMap -> GridMap
rotate (px,py) = Map.mapKeys $ \(x,y) ->
    let dx = x - px
        dy = y - py
    in (px + dy, py - dx)

translate :: (Int -> Int) -> (Int -> Int) -> GridMap -> GridMap
translate fx fy = Map.mapKeys (\(x,y) -> (fx x,fy y))

flipVertical :: Int -> GridMap -> GridMap
flipVertical py = translate id (\y -> py*2 - y)

flipHorizontal :: Int -> GridMap -> GridMap
flipHorizontal px = translate (\x -> px*2 - x) id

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
