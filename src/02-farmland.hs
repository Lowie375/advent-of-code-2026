------------------------------
-- PART 1 SOLUTION FUNCTION --
------------------------------
travel :: FilePath -> IO ()
travel path = do
    rawData <- readFile path
    let dist = traverseLoop "oygbvr" rawData 0
    putStrLn ("Distance travelled: " ++ (show dist))
    return ()

-- Computes the distance travelled along a looping path
traverseLoop :: [Char] -> [Char] -> Integer -> Integer
traverseLoop _ [] dist = dist
traverseLoop (p:ps) (x:xs) dist
    | p == x = traverseLoop (ps ++ [p]) xs (dist+1)
    | otherwise = traverseLoop (ps ++ [p]) (x:xs) (dist+1)
