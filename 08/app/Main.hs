module Main (main) where

import Text.Parsec
import Text.Parsec.String
import Text.Parsec.Char qualified as PC

main :: IO ()
main = do
    contents <- readFile "input.txt"
    case parse (parseInput <* eof) "" contents of
        Left e -> print e
        Right d -> do
            let pws = pwStart d
                pwl = pwLength d
                final = something (pws + pwl) 1 (seed d)
                pw = take pwl $ drop (pws - 1) final
            print pw



data Details = Details { seed     :: String
                       , pwStart  :: Int
                       , pwLength :: Int
                       }
  deriving (Show)

-- doing
substring :: Int -> String -> String
substring n = reverse . take n . drop (n-1)

something :: Int -> Int -> String -> String
something threshold n input 
    | threshold <= length input = input
    | otherwise = 
        let sub = substring n input
        in  something threshold (n+1) $ input <> sub

-- parsing
whitespace :: [Char]
whitespace = " \t\r\n"

parseInput :: Parser Details
parseInput = do
    _ <- PC.string "Seed: "
    s <- many1 $ noneOf whitespace
    _ <- skipMany $ oneOf whitespace
    _ <- PC.string "Password start: "
    pws <- read <$> many1 digit
    _ <- skipMany $ oneOf whitespace
    _ <- PC.string "Password length: "
    pwl <- read <$> many1 digit
    _ <- skipMany $ oneOf whitespace
    pure $ Details { seed = s, pwStart = pws, pwLength = pwl }