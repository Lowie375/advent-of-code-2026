import Text.Read (readMaybe)
import Data.Text (split, pack, unpack)

-- NOTE: This could be optimized by using a dictionary/tree structure

------------------------------
-- PART 1 SOLUTION FUNCTION --
------------------------------
getTopThree :: FilePath -> IO ()
getTopThree path = do
    rawData <- readFile path
    let nums = filterInvalid (map readAsInteger (map unpack (split (=='\n') (pack rawData))))
        sortedHist = quicksort (\ (ka, va) (kb, vb) -> va > vb) (histogram nums)
        topThree = take 3 sortedHist
        product = foldr (\ (k, v) acc -> k * acc) 1 topThree
    putStrLn "Top 3 IDs:"
    putStr (foldr (\ x acc -> x ++ acc) "" (map (\ (k, v) -> "  " ++ (show k) ++ " (" ++ (show v) ++ " times)\n") topThree))
    putStrLn ("Product: " ++ (show product))
    return ()

------------------------------
-- PART 2 SOLUTION FUNCTION --
------------------------------
getBottomThree :: FilePath -> IO ()
getBottomThree path = do
    rawData <- readFile path
    let nums = filterInvalid (map readAsInteger (map unpack (split (=='\n') (pack rawData))))
        sortedHist = quicksort (\ (ka, va) (kb, vb) -> va < vb) (histogram nums)
        botThree = take 3 sortedHist
        product = foldr (\ (k, v) acc -> k * acc) 1 botThree
    putStrLn "Bottom 3 IDs:"
    putStr (foldr (\ x acc -> x ++ acc) "" (map (\ (k, v) -> "  " ++ (show k) ++ " (" ++ (show v) ++ " times)\n") botThree))
    putStrLn ("Product: " ++ (show product))
    return ()

-- Performs quicksort on a list, using the given comparator
-- Adapted from section 2.4.1 of https://www.haskell.org/tutorial/goodies.html
quicksort :: (Ord a) => (a -> a -> Bool) -> [a] -> [a]
quicksort _ [] = []
quicksort comp (x:xs) = (quicksort comp [y | y <- xs, (comp y x)]) ++ [x] ++ (quicksort comp [y | y <- xs, not (comp y x)])

-- Filters out invalid values from a list of (Maybe x)
filterInvalid :: (Eq x) => [Maybe x] -> [x]
filterInvalid [] = []
filterInvalid ((Just x):xs) = x:(filterInvalid xs)
filterInvalid (Nothing:xs) = filterInvalid xs

-- Reads a string as an integer
readAsInteger :: String -> Maybe Integer
readAsInteger x = readMaybe x :: Maybe Integer

-- Increments the value at key x by 1, or sets it to 1 if it doesn't already exist
increment :: (Eq k, Num v) => [(k, v)] -> k -> [(k, v)]
increment [] x = [(x, 1)]
increment ((k, v):ks) x
    | k == x = (k, v+1):ks
    | otherwise = (k, v):(increment ks x)

-- Creates a histogram of the values in a list
histogram :: (Eq k) => [k] -> [(k, Integer)]
histogram = histogramHelper []

histogramHelper :: (Eq k, Num v) => [(k, v)] -> [k] -> [(k, v)]
histogramHelper l [] = l
histogramHelper l (k:ks) = histogramHelper (increment l k) ks