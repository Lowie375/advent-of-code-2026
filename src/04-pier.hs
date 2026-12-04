import Data.Maybe (isNothing)

------------------------------
-- PART 1 SOLUTION FUNCTION --
------------------------------
replaceBarcodes :: FilePath -> IO ()
replaceBarcodes path = do
    rawData <- readFile path
    let barcodes = split (=='\n') rawData
        cost = sum (map bestInstructionLength barcodes)
    putStrLn ("Total instruction cost: " ++ (show cost))
    return ()

-- Finds the minimum instructionn length needed to properly represent a barcode
bestInstructionLength :: [Char] -> Integer
bestInstructionLength = bestInstructionLengthHelper 1

bestInstructionLengthHelper :: Integer -> [Char] -> Integer
bestInstructionLengthHelper _ [] = 0
bestInstructionLengthHelper i code
    | isNothing ins = bestInstructionLengthHelper (i+1) code
    | otherwise = i
    where ins = extractInstructions i code

-- Extracts critical characters from a barcode
-- Returns Nothing if different characters must occupy the same spot
extractInstructions :: Integer -> [Char] -> Maybe [Char]
extractInstructions n = extractInstructionsHelper (qString n)

extractInstructionsHelper :: [Char] -> [Char] -> Maybe [Char]
extractInstructionsHelper ins [] = (Just ins)
extractInstructionsHelper (i:is) (c:cs)
    | i == '?'           = extractInstructionsHelper (is ++ [c]) cs
    | c == '?' || i == c = extractInstructionsHelper (is ++ [i]) cs
    | otherwise          = Nothing

-- Splits a list into multiple sublists, separating at elements that pass the given condition
split :: (t -> Bool) -> [t] -> [[t]]
split _ [] = [[]]
split cond (c:cs)
    | cond c = []:(h:rest)
    | otherwise = (c:h):rest
    where
        (h:rest) = split cond cs

-- Creates a string of question marks of the given length
qString :: Integer -> [Char]
qString n = ['?' | _ <- [1..n]]

-- Replaces occurrences of element x in a list with element y
--replace :: (Eq t) => t -> t -> [t] -> [t]
--replace _ _ [] = []
--replace x y (l:ls)
--    | l == x    = y:(replace x y ls)
--    | otherwise = l:(replace x y ls)

-- Fills unknown instructions to complete an instruction set
--fillUnknowns :: [Char] -> [Char]
--fillUnknowns ins = replace '?' (findFiller ins) ins

-- Finds a safe filler character to use for unknown instructions in an instruction set
--findFiller :: [Char] -> Char
--findFiller [] = 'g'
--findFiller (i:is)
--    | i == '?'  = findFiller is
--    | otherwise = i