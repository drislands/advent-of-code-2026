{-# LANGUAGE LambdaCase #-}

module Two where

import Control.Monad (guard)
import Data.Char (intToDigit)
import Numeric (showIntAtBase)

import Data.Set (Set)
import qualified Data.Set as Set
import Data.Maybe (catMaybes)

solve :: String -> Int
solve s = 
    let buttons = catMaybes $ map mkButton $ words s
        nums    = thing (Set.singleton 0,Set.empty) buttons
    in sum $ Set.toList nums

thing :: (Set Int,Set Int) -> [Button] -> Set Int
thing (ins,xs) bs  
  | ins == Set.empty = xs
  | otherwise =
    let combos = Set.fromList [(i,b) | i <- Set.toList ins, b <- bs]
        rs     = Set.map (uncurry safeApply) combos
        rs'    = Set.difference rs xs
    in thing (rs',Set.union xs rs') bs

data Button = Append Int
            | Times  Int
            | Divide Int
            | Replace Int Int
            | Oct
            | Backspace
  deriving (Eq,Show,Ord)

safeApply :: Int -> Button -> Int
safeApply x b = 
    let r = apply x b
    in  if r > 9999 then x else r


apply :: Int -> Button -> Int
apply 0 = \case
    Append  x   -> x
    Times   _   -> 0
    Divide  _   -> 0
    Replace 0 y -> y
    Replace _ _ -> 0
    Oct         -> 0
    Backspace   -> 0
apply i = \case
    Append  x   -> (i * 10) + x
    Times   x   -> i * x
    Divide  x   -> i `div` x
    Replace x y -> replace x y
    Oct         -> read $ showIntAtBase 8 intToDigit i ""
    Backspace   -> i `div` 10
  where
    replace :: Int -> Int -> Int
    replace x y =
        let s  = show i
            xc = intToDigit x
            yc = intToDigit y
        in  read [if c == xc then yc else c | c <- s]

mkButton :: String -> Maybe Button
mkButton s = do
    s' <- unwrap
    case s' of
        '*' : x -> pure $ Times $ read x
        '/' : x -> pure $ Divide $ read x
        x : '-':'>' : y -> pure $ Replace (read [x]) (read y)
        "oct" -> pure Oct
        "bksp" -> pure Backspace
        x -> pure $ Append $ read x
  where
    unwrap :: Maybe String
    unwrap = do
        let (front,rest) = span (=='[') s
            (rest',back) = break (==']') rest
        guard $ front == "[" && back == "]"
        pure rest'