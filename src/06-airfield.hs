import Data.List (partition, find)

type ID = String
type GraphNode = (String, [String])
type GraphEdge = (String, String)

------------------------------
-- PART 1 SOLUTION FUNCTION --
------------------------------
findMiddleLight :: FilePath -> IO ()
findMiddleLight path = do
    rawData <- readFile path
    let insLines = split (=='\n') rawData
        insPairs = map (\ (id:conn:[]) -> (id, split (==',') conn)) (map (split (=='-')) insLines)
        edges = concat (map (\ (id, conn) -> (zip (replicate (length conn) id) conn) ++ (zip conn (replicate (length conn) id)))
                            insPairs)
        graph = makeGraph edges
        corners = filter (\ (id, n) -> length n == 2) graph 
        [(startA, _)] = take 1 corners
        distMapA = (findDistances startA graph)
        (oppositeA, diameter) = foldr distMax ("NULL", -1) distMapA
        [(startB, _)] = take 1 (filter (\ (id, nl) -> id /= startA && id /= oppositeA) corners)
        distMapB = (findDistances startB graph)
        candidates = map (\ (id, dist) -> id) (filter (\ (id, dist) -> dist == diameter `div` 2) distMapA)
        [(middle, _)] = take 1 (filter (\ (id, dist) -> id `elem` candidates && dist == diameter `div` 2) distMapB)
    putStrLn ("Middle light has ID " ++ middle)
    return ()

-- Converts a list of edges into an adjacency list graph
makeGraph :: [GraphEdge] -> [GraphNode]
makeGraph [] = []
makeGraph ((origin, dest):rest) = (origin, neighbours):(makeGraph newRest)
    where
        (otherNeighbours, newRest) = partition (\ (a, b) -> a == origin) rest
        neighbours = dest:(map (\ (a, b) -> b) otherNeighbours)

-- Splits a list into multiple sublists, separating at elements that pass the given condition
split :: (t -> Bool) -> [t] -> [[t]]
split _ [] = [[]]
split cond (c:cs)
    | cond c = []:(h:rest)
    | otherwise = (c:h):rest
    where
        (h:rest) = split cond cs

-- Finds the shortest distances from a start ID to all other IDs in a graph
findDistances :: ID -> [GraphNode] -> [(ID, Integer)]
findDistances start graph = findDistancesHelper [] graph ((start, 0):[])

findDistancesHelper :: [ID] -> [GraphNode] -> [(ID, Integer)] -> [(ID, Integer)]
findDistancesHelper _ _ [] = []
findDistancesHelper vis graph ((curr, dist):rest)
    | curr `elem` vis = (findDistancesHelper vis graph rest)
    | otherwise = (curr, dist):(findDistancesHelper (curr:vis) graph newRest)
    where
        (Just (_, nl)) = find (\ (id, nl) -> id == curr) graph
        newRest = rest ++ (map (\ id -> (id, dist+1)) (filter (\ id -> id `notElem` vis) nl))

-- Returns the maximum of two graph distance pairs
distMax :: (ID, Integer) -> (ID, Integer) -> (ID, Integer)
distMax (ia, da) (ib, db)
    | da > db = (ia, da)
    | otherwise = (ib, db)