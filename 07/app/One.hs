module One where

import Text.Parsec.String
import Text.Parsec.Char qualified as PC
import Text.Parsec

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Either

type Coord = (Int,Int)
data Delta = Plus Int
           | Minus Int
    deriving (Show)
type Deltas = (Delta,Delta)

data Instruction = At Coord
                 | From Deltas String
                 | Between String String
    deriving (Show)

type LocationMap = Map String Instruction

solve :: String -> Coord
solve s =
  let parsed = concat $ rights $ map (parse (parseInput <* eof) "") (lines s)
      lm = Map.fromList parsed
      mDest = process "SHOVEL" lm
  in case mDest of
      Right c -> c
      Left e -> error e

-- processing
process :: String -> LocationMap -> Either String Coord
process location lm = do
  i <- lookupEither location lm
  case i of
    At c -> pure c
    From ds dest -> do
      dc <- process dest lm
      pure $ apply ds dc
    Between dest1 dest2 -> do
      (x1,y1) <- process dest1 lm
      (x2,y2) <- process dest2 lm
      let halfX = (x1 + x2) `div` 2
          halfY = (y1 + y2) `div` 2
      pure (halfX,halfY)

lookupEither :: String -> LocationMap -> Either String Instruction
lookupEither s lm = case Map.lookup s lm of
    Just c -> Right c
    Nothing -> Left $ "Could not find " <> s

apply :: Deltas -> Coord -> Coord
apply (dx,dy) (x,y) = (apply' dx x,apply' dy y)

apply' :: Delta -> Int -> Int
apply' = \case
  Plus x -> (+ x)
  Minus x -> subtract x

-- parsing
type Command = (String,Instruction)

parseInput :: Parser [Command]
parseInput = many parseEntry

parseEntry :: Parser Command
parseEntry = do
  command <- parseCommand
  skipMany (oneOf " \t\r\n")
  return command

parseCommand :: Parser Command
parseCommand = choice (map try commandParsers)

commandParsers :: [Parser Command]
commandParsers = [ parseAt
                 , parseBetween
                 , parseFrom
                 ]

parseLocation :: Parser String
parseLocation = many1 $ noneOf " "

parseDelta :: Parser Delta
parseDelta = do
  op <- choice [PC.char '+',PC.char '-']
  num <- read <$> many1 digit
  case op of
    '+' -> pure $ Plus num
    '-' -> pure $ Minus num
    _ -> undefined

parseCoords :: Parser Coord
parseCoords = do
  xs <- read <$> many1 digit
  _comma <- char ','
  ys <- read <$> many1 digit
  pure (xs,ys)

parseAt :: Parser Command
parseAt = do
  location <- parseLocation
  _isat <- PC.string " is at "
  coords <- parseCoords
  pure $ (location,At coords)

parseFrom :: Parser Command
parseFrom = do
  location <- parseLocation
  _isat <- PC.string " is "
  dx <- parseDelta
  _comma <- PC.char ','
  dy <- parseDelta
  _from <- PC.string " from "
  destination <- parseLocation
  pure (location,From (dx,dy) destination) 

parseBetween :: Parser Command
parseBetween = do
  location <- parseLocation
  _isbetween <- PC.string " is between "
  dest1 <- parseLocation
  _and <- PC.string " and "
  dest2 <- parseLocation
  pure (location,Between dest1 dest2)
