import Data.List (elemIndex)
import Data.Maybe (fromJust)

calcDistance :: Int -> Int -> Int -> Int
calcDistance size current target = ((target - current - 1) `mod` size) + 1

reorderIt :: String -> String -> String
reorderIt order instructions = concatMap (\color -> replicate (countColor color) color) order
    where
        countColor c = length $ filter (== c) instructions                 

main :: IO ()
main = do
    putStrLn "Start..."
    contents <- readFile "input/aoc_2026_d2.txt"
    let order = "roygbv"
        p2ordering = "rvbgyo"
        input = head $ lines contents

        toIndex c = fromJust (elemIndex c order)

        result1 = foldl (\acc c -> acc + calcDistance 6 acc (toIndex c)) 0 input
        result2 = foldl (\acc c -> acc + calcDistance 6 acc (toIndex c)) 0 (reorderIt p2ordering input)

    putStrLn $ "Result - Part 1: " ++ show result1
    putStrLn $ "Result - Part 2: " ++ show result2

