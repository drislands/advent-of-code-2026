module Main (main) where

    import Data.List (groupBy,sort)
    import Data.Foldable (product)
    
    main :: IO ()
    main = do
        contents <- readFile "input.txt" 
        let nums = map read $ words contents
            grouped = groupBy (==) $ sort nums
            counted = map (\xs@(x:_) -> (length xs,x)) grouped
            top3 = take 3 $ reverse $ sort counted
        (print . show) $ product $ map snd top3