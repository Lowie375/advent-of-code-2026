import Data.Set

------------------------------
-- PART 1 SOLUTION FUNCTION --
------------------------------
threeButtonNumbers :: FilePath -> IO ()
threeButtonNumbers path = do
    rawData <- readFile path
    let rawIns = (splitList (==' ') rawData)
        cleanIns = Prelude.map (\ s -> ((Prelude.drop 1) . (Prelude.take (length s - 1))) s) rawIns
        ins = Prelude.map parseInstruction cleanIns
        reachable = applyInstructions 3 ins (singleton 0)
        total = Data.Set.foldr (\ x acc -> x + acc) 0 reachable
    putStrLn ("Found " ++ show (Data.Set.size reachable) ++ " numbers")
    putStrLn ("Sum: " ++ show total)
    return ()

------------------------------
-- PART 2 SOLUTION FUNCTION --
------------------------------
reachableNumbers :: FilePath -> IO ()
reachableNumbers path = do
    rawData <- readFile path
    let rawIns = (splitList (==' ') rawData)
        cleanIns = Prelude.map (\ s -> ((Prelude.drop 1) . (Prelude.take (length s - 1))) s) rawIns
        ins = Prelude.map parseInstruction cleanIns
        reachable = applyInstructionsInf ins empty (singleton 0)
        total = Data.Set.foldr (\ x acc -> x + acc) 0 reachable
    putStrLn ("Found " ++ show (Data.Set.size reachable) ++ " numbers")
    putStrLn ("Sum: " ++ show total)
    return ()

-- Recursively applies all instructions to all numbers in a set x times
applyInstructions :: Integer -> [(Integer -> Integer)] -> Set Integer -> Set Integer
applyInstructions 0 _ set = set
applyInstructions x ins set = union set (applyInstructions (x-1) ins newSet)
    where
        newSet = unions (Prelude.map (\ i -> Data.Set.map i set) ins)

-- Recursively applies all instructions to all numbers in a set until no new numbers are found
applyInstructionsInf :: [(Integer -> Integer)] -> Set Integer -> Set Integer -> Set Integer
applyInstructionsInf ins visited set
    | Data.Set.null set = visited
    | otherwise = (applyInstructionsInf ins newVisited newSet)
    where
        reached = unions (Prelude.map (\ i -> Data.Set.map i set) ins)
        newVisited = (union visited set)
        newSet = difference (Data.Set.filter (\ i -> i < 10000) reached) newVisited       

-- Parses a text instruction into a usable function
parseInstruction :: [Char] -> (Integer -> Integer)
parseInstruction "oct" = toOctal
parseInstruction "bksp" = backspace
parseInstruction ('*':a) = (* (read a :: Integer))
parseInstruction ('/':a) = (`div` (read a :: Integer))
parseInstruction (a:'-':'>':b:[]) = replaceDigits a b
parseInstruction a = (+ (read a :: Integer)) . (* 10)

-- Converts a number to its octal representation
toOctal :: Integer -> Integer
toOctal 0 = 0
toOctal n = m + 10*(toOctal d)
    where
        d = n `div` 8
        m = n `mod` 8

-- Removes the last digit from a number
backspace :: Integer -> Integer
backspace n = n `div` 10

-- Replaces all occurrences of digit x in a number with digit y
replaceDigits :: Char -> Char -> Integer -> Integer
replaceDigits x y num = read (replace x y (show num)) :: Integer

-- Replaces all occurrences of character x in a string with character y
replace :: Char -> Char -> [Char] -> [Char]
replace _ _ [] = []
replace x y (c:cs)
    | c == x    = y:(replace x y cs)
    | otherwise = c:(replace x y cs)

-- Splits a list into multiple sublists, separating at elements that pass the given condition
splitList :: (t -> Bool) -> [t] -> [[t]]
splitList _ [] = [[]]
splitList cond (c:cs)
    | cond c = []:(h:rest)
    | otherwise = (c:h):rest
    where
        (h:rest) = splitList cond cs