------------------------------
-- PART 1 SOLUTION FUNCTION --
------------------------------
findSquares :: FilePath -> IO ()
findSquares path = do
    rawData <- readFile path
    let coords = reverse (readTrees rawData)
        squares = countSquares coords
    putStrLn ("Found " ++ (show squares) ++ " tree squares")
    return ()

-- Creates a list of coordinates containing a tree ("#")
readTrees :: [Char] -> [(Integer, Integer)]
readTrees = readTreesHelper [] 0 0

readTreesHelper :: [(Integer, Integer)] -> Integer -> Integer -> [Char] -> [(Integer, Integer)]
readTreesHelper l _ _ [] = l
readTreesHelper l x y (c:cs)
    | c == '#'  = readTreesHelper ((x, y):l) (x+1) y cs
    | c == '\n' = readTreesHelper l 0 (y+1) cs
    | otherwise = readTreesHelper l (x+1) y cs

-- Counts the number of squares in a grid
countSquares :: [(Integer, Integer)] -> Integer
countSquares [] = 0
countSquares ((x, y):rest) = 
    let line = filter (\ (i, j) -> j == y && i > x) rest
    in (countSquaresHelper (x, y) line rest) + (countSquares rest)

countSquaresHelper :: (Integer, Integer) -> [(Integer, Integer)] -> [(Integer, Integer)] -> Integer
countSquaresHelper _ [] _ = 0
countSquaresHelper (x, y) ((a, b):line) rest
    | (length matches) == 2 = 1 + (countSquaresHelper (x, y) line rest)
    | otherwise = countSquaresHelper (x, y) line rest
    where
        delta = a - x
        matches = filter (\ (i, j) -> j == (y+delta) && (i == x || i == a)) rest