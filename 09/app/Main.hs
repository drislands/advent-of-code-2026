module Main (main) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes)

main :: IO ()
main = do
    contents <- readFile "input.txt"
    let b = mkBoard contents
        b' = deduceToCompletion b
    print $ getCosts b'


printBoard :: Board -> IO ()
printBoard b = do
    let ((mx,my),_) = Map.findMax b
    flip mapM_ [0..my] $ \y -> do
        let dots = map show $ catMaybes $ flip map [0..mx] $ \x -> Map.lookup (x,y) b
        putStrLn $ concat dots

data Spot = Obstruction
          | Damaged
          | Vertical
          | Horizontal
          | CornerF
          | Corner7
          | CornerL
          | CornerJ
  deriving (Eq)

instance Show Spot where
    show = \case
        Obstruction -> "#"
        Damaged     -> "."
        Vertical    -> "|"
        Horizontal  -> "-"
        CornerF     -> "F"
        Corner7     -> "7"
        CornerL     -> "L"
        CornerJ     -> "J"

cost :: Spot -> Int
cost = \case
    Vertical   -> 2
    Horizontal -> 3
    CornerF    -> 5
    Corner7    -> 7
    CornerL    -> 11
    CornerJ    -> 13
    _          -> 0

spotMap :: Map Char Spot
spotMap = Map.fromList [ ('#',Obstruction)
                       , ('.',Damaged)
                       , ('|',Vertical)
                       , ('-',Horizontal)
                       , ('F',CornerF)
                       , ('7',Corner7)
                       , ('L',CornerL)
                       , ('J',CornerJ)
                       ]


type Coord = (Int,Int)
type Board = Map Coord Spot

mkBoard :: String -> Board
mkBoard = snd . foldl go ((0,0),Map.empty)
  where
    go :: (Coord,Board) -> Char -> (Coord,Board)
    go ((x,y),b) c = case Map.lookup c spotMap of
        Just s -> 
            let b' = Map.insert (x,y) s b
            in  ((x+1,y),b')
        Nothing -> ((0,y+1),b)

getCosts :: Board -> Int
getCosts = sum . map getCost . Map.toList

getCost :: ((Int,Int),Spot) -> Int
getCost ((x,y),spot) =
    let mult = 1 + (x * 1000) + y
        base = cost spot
    in mult * base


deduceToCompletion :: Board -> Board
deduceToCompletion b =
    let b' = deduceBoard b
    in if b' /= b then deduceToCompletion b' else b

deduceBoard :: Board -> Board
deduceBoard b = Map.mapWithKey update b
  where
    update k spot = case deduceSpot k b of
        Nothing -> spot
        Just spot' -> spot'

deduceSpot :: Coord -> Board -> Maybe Spot
deduceSpot c@(x,y) b = case getConnectionOptions c b of
    [(n1,_),(n2,_)] -> Just $ pickSpot n1 n2
    ns -> case filter ((/= Damaged) . snd) ns of
        [(n1,_),(n2,_)] -> Just $ pickSpot n1 n2
        _ -> Nothing
  where
    pickSpot (x1,y1) (x2,y2) 
        | (x1 < x && x2 > x) || (x2 < x && x1 > x) = Horizontal
        | (y1 < y && y2 > y) || (y2 < y && y1 > y) = Vertical
        | (x1 < x && y2 > y) || (x2 < x && y1 > y) = Corner7
        | (x1 > x && y2 > y) || (x2 > x && y1 > y) = CornerF
        | (x1 < x && y2 < y) || (x2 < x && y1 < y) = CornerJ
        | (x1 > x && y2 < y) || (x2 > x && y1 < y) = CornerL
        | otherwise = undefined

getConnectionOptions :: Coord -> Board -> [(Coord,Spot)]
getConnectionOptions c@(x,y) b = 
    catMaybes $ case Map.lookup c b of
        Just Damaged -> [n,e,s,w]
        -- Just Corner7 -> [w,s]
        -- Just CornerF -> [e,s]
        -- Just CornerJ -> [n,w]
        -- Just CornerL -> [n,e]
        _ -> []
  where
    n = case Map.lookup (x,y-1) b of
        Just neighbor | neighbor `elem` [Damaged,Vertical,CornerF,Corner7] -> (,neighbor) <$> Just (x,y-1)
        _ -> Nothing
    s = case Map.lookup (x,y+1) b of
        Just neighbor | neighbor `elem` [Damaged,Vertical,CornerL,CornerJ] -> (,neighbor) <$> Just (x,y+1)
        _ -> Nothing
    e = case Map.lookup (x+1,y) b of
        Just neighbor | neighbor `elem` [Damaged,Horizontal,Corner7,CornerJ] -> (,neighbor) <$> Just (x+1,y)
        _ -> Nothing
    w = case Map.lookup (x-1,y) b of
        Just neighbor | neighbor `elem` [Damaged,Horizontal,CornerL,CornerF] -> (,neighbor) <$> Just (x-1,y)
        _ -> Nothing