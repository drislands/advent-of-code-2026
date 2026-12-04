module Main (main) where
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)

roygbv :: String
roygbv = "oygbvr"

priorities :: String
priorities = "rvbgyo"

infinitrip :: [Char]
infinitrip = concat $ repeat roygbv

main :: IO ()
main = do
    contents <- readFile "input.txt"
    let tot = fst $ foldl move (0,infinitrip) $ sort' contents
    print tot

sort' :: [Char] -> [Char]
sort' cs = 
    let m = foldr (Map.alter go) Map.empty cs
        totals = zip priorities ((flip map) priorities (\c -> fromMaybe 0 $ Map.lookup c m))
    in concat $ map (\(c,t) -> replicate t c) totals
  where
    go :: Maybe Int -> Maybe Int
    go Nothing = Just 1
    go (Just n) = Just (n + 1)


move :: (Int,[Char]) -> Char -> (Int,[Char])
move (tot,cs) c = 
    if not (c `elem` roygbv) then (tot,cs) else
        let (first,rest) = break (==c) cs
        in  (tot + length first + 1,drop 1 rest)