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

------------------------------
-- PART 2 SOLUTION FUNCTION --
------------------------------
replaceFullBarcode :: FilePath -> IO ()
replaceFullBarcode path = do
    rawData <- readFile path
    let lines = split (=='\n') rawData
        barcode = concat lines
        cost = bestInstructionLength barcode
    putStrLn ("Instruction cost: " ++ (show cost))
    return ()

-- Finds the minimum instruction length needed to properly represent a barcode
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