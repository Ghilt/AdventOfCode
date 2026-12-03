import qualified Data.Set as Set

type Trees = Set.Set (Int, Int)

toTrees :: [String] -> Trees
toTrees inputRows = Set.fromList [(x,y) | (y, row) <- zip [0..] inputRows, (x, c) <- zip [0..] row, c == '#']

squareSearch :: (Int, Int) -> Int -> Trees -> Int
squareSearch (topLeftX, topLeftY) sizeLimit trees = length allPossible 
    where 
        allPossible = [ (topRight, bottomLeft, bottomRight)
                      | sideLength <- [1..sizeLimit - topLeftX], 
                      let topRight    = (topLeftX + sideLength, topLeftY)
                          bottomLeft  = (topLeftX, topLeftY + sideLength)
                          bottomRight = (topLeftX + sideLength, topLeftY + sideLength), 
                          all (`Set.member` trees) [topRight, bottomLeft, bottomRight]
                      ]

squareSearchWithRotations :: (Int, Int) -> Int -> Trees -> Int
squareSearchWithRotations (topLeftX, topLeftY) sizeLimit trees = length allPossible 
    where 
        allPossible = [ (topRight, bottomLeft, bottomRight)
                      | sideLength <- [1..sizeLimit], -- Need a looser bound here -> since the rotated square can 'stick out'
                      (xDelta, yDelta) <- [ (d, sideLength - d) | d <- [sideLength, sideLength - 1 .. 1] ],
                      let topRight    = (topLeftX + xDelta, topLeftY + yDelta)
                          bottomLeft  = (topLeftX - yDelta, topLeftY + xDelta)
                          bottomRight = (topLeftX + xDelta - yDelta, topLeftY + yDelta + xDelta), 
                          all (`Set.member` trees) [topRight, bottomLeft, bottomRight]
                      ]

main :: IO ()
main = do
    putStrLn "Start..."
    contents <- readFile "input/aoc_2026_d3.txt"
    let input = lines contents
        sizeLimit = length input 
        trees = toTrees input
        --part1 = sum $ map (\t -> squareSearch t sizeLimit trees) (Set.toList trees) this is the same as with list comprehension
        part1 = sum [ squareSearch t sizeLimit trees | t <- Set.toList trees ]
        part2 = sum [ squareSearchWithRotations t sizeLimit trees | t <- Set.toList trees ]


    putStrLn $ "Result - Part 1: " ++ show part1
    putStrLn $ "Result - Part 2: " ++ show part2
