import GHC.Num (integerFromInt)

------------------------------
-- PART 1 SOLUTION FUNCTION --
------------------------------
travel :: FilePath -> IO ()
travel path = do
    rawData <- readFile path
    let dist = traverseLoop "oygbvr" rawData 0
    putStrLn ("Distance travelled: " ++ (show dist))
    return ()

------------------------------
-- PART 2 SOLUTION FUNCTION --
------------------------------
travelGreedy :: FilePath -> IO ()
travelGreedy path = do
    rawData <- readFile path
    let hist = histogram rawData
        dist = traverseLoopGreedy "oygbvr" hist 0
    putStrLn ("Distance travelled: " ++ (show dist))
    return ()

-- Computes the distance travelled along a looping path
traverseLoop :: [Char] -> [Char] -> Integer -> Integer
traverseLoop _ [] dist = dist
traverseLoop (p:ps) (x:xs) dist
    | p == x = traverseLoop (ps ++ [p]) xs (dist+1)
    | otherwise = traverseLoop (ps ++ [p]) (x:xs) (dist+1)

-- Computes the distance travelled along a looping path, always using the best unused instruction available
traverseLoopGreedy :: [Char] -> [(Char, Integer)] -> Integer -> Integer
traverseLoopGreedy _ [] dist = dist + 1
traverseLoopGreedy ps hist dist = traverseLoopGreedy ('-':(take sub1 ps)) (remove hist farthest) (dist + travelDist)
    where
        sub1 = (length ps - 1)
        (farthest:_) = drop sub1 ps
        bestInstCount = get hist farthest
        travelDist = (integerFromInt (length ps))*bestInstCount - 1

-- Creates a histogram of the values in a list
histogram :: (Eq k) => [k] -> [(k, Integer)]
histogram = histogramHelper []

histogramHelper :: (Eq k, Num v) => [(k, v)] -> [k] -> [(k, v)]
histogramHelper l [] = l
histogramHelper l (k:ks) = histogramHelper (increment l k) ks

-- Increments the value at key x by 1, or sets it to 1 if it doesn't already exist
increment :: (Eq k, Num v) => [(k, v)] -> k -> [(k, v)]
increment [] x = [(x, 1)]
increment ((k, v):ks) x
    | k == x = (k, v+1):ks
    | otherwise = (k, v):(increment ks x)

-- Removes the pair with key x
remove :: (Eq k, Num v) => [(k, v)] -> k -> [(k, v)]
remove [] _ = []
remove ((k, v):ks) x
    | k == x = ks
    | otherwise = (k, v):(remove ks x)

-- Returns the value at key x, or 0 if key x is not present
get :: (Eq k, Num v) => [(k, v)] -> k -> v
get [] _ = 0
get ((k, v):ks) x
    | k == x = v
    | otherwise = get ks x