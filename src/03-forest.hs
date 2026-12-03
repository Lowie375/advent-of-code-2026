------------------------------
-- PART 1 SOLUTION FUNCTION --
------------------------------
findAlignedSquares :: FilePath -> IO ()
findAlignedSquares path = do
    rawData <- readFile path
    let coords = reverse (readTrees rawData)
        squares = countAlignedSquares coords
    putStrLn ("Found " ++ (show squares) ++ " grid-aligned squares")
    return ()

------------------------------
-- PART 2 SOLUTION FUNCTION --
------------------------------
findSquares :: FilePath -> IO ()
findSquares path = do
    rawData <- readFile path
    let coords = reverse (readTrees rawData)
        maxCoord = foldr (\ (x, y) m -> max m (max x y)) 0 coords
        squares = countSquares maxCoord coords
    putStrLn ("Found " ++ (show squares) ++ " squares")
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

-- Counts the number of grid-aligned squares in a grid
countAlignedSquares :: [(Integer, Integer)] -> Integer
countAlignedSquares [] = 0
countAlignedSquares ((x, y):rest) = 
    let line = filter (\ (i, j) -> j == y && i > x) rest
    in (countAlignedSquaresHelper (x, y) line rest) + (countAlignedSquares rest)

countAlignedSquaresHelper :: (Integer, Integer) -> [(Integer, Integer)] -> [(Integer, Integer)] -> Integer
countAlignedSquaresHelper _ [] _ = 0
countAlignedSquaresHelper (x, y) ((a, b):line) rest
    | matches == 2 = 1 + (countAlignedSquaresHelper (x, y) line rest)
    | otherwise = countAlignedSquaresHelper (x, y) line rest
    where
        delta = a - x
        matches = length (filter (\ (i, j) -> j == (y+delta) && (i == x || i == a)) rest)

-- Counts the total number of squares in a grid, regardless of grid alignment
countSquares :: Integer -> [(Integer, Integer)] -> Integer
countSquares _ [] = 0
countSquares m ((x, y):rest) = 
    let quad = filter (\ (a, b) -> b >= y && a > x &&
                                   a-(b-y) >= 0 && x-(b-y) >= 0 &&
                                   y+(a-x) <= m && b+(a-x) <= m)
                      rest
    in (countSquaresHelper (x, y) quad rest) + (countSquares m rest)

countSquaresHelper :: (Integer, Integer) -> [(Integer, Integer)] -> [(Integer, Integer)] -> Integer
countSquaresHelper _ [] _ = 0
countSquaresHelper (x, y) ((a, b):quad) rest
    | matches == 2 = 1 + (countSquaresHelper (x, y) quad rest)
    | otherwise = countSquaresHelper (x, y) quad rest
    where
        dx = a-x
        dy = b-y
        matches = length (filter (\ (i, j) -> (i == (a-dy) && j == (b+dx)) || (i == (x-dy) && j == (y+dx))) rest)