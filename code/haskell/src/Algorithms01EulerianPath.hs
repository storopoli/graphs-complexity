module Algorithms01EulerianPath where

import Data.List (intercalate)
import qualified Data.Map as Map
import qualified Data.Set as Set

-- | Graph represented as adjacency map with edge multiplicity
type EdgeGraph = Map.Map Int (Map.Map Int Int)

-- | Create graph from adjacency matrix
createEdgeGraph :: [[Int]] -> EdgeGraph
createEdgeGraph matrix =
    Map.fromList $ zipWith createVertex [0 ..] matrix
  where
    createVertex i row =
        (i, Map.fromList [(j, count) | (j, count) <- zip [0 ..] row, count > 0])

-- | Get degree of a vertex (sum of all edge multiplicities)
degree :: EdgeGraph -> Int -> Int
degree graph vertex =
    case Map.lookup vertex graph of
        Nothing -> 0
        Just neighbors -> sum (Map.elems neighbors)

-- | Check if edge exists and remove it
removeEdge :: EdgeGraph -> Int -> Int -> EdgeGraph
removeEdge graph u v =
    updateVertex v u (updateVertex u v graph)
  where
    updateVertex from to =
        Map.adjust (Map.update (\count -> if count > 1 then Just (count - 1) else Nothing) to) from

-- | Find any neighbor of a vertex
findNeighbor :: EdgeGraph -> Int -> Maybe Int
findNeighbor graph vertex =
    Map.lookup vertex graph >>= fmap fst . Map.lookupMin

{- | Find Eulerian path or circuit in an undirected graph using Hierholzer's algorithm.
Time complexity: O((V + E) log V) using Data.Map
Space complexity: O(V + E)
-}
findEulerianPath :: EdgeGraph -> [Int]
findEulerianPath graph
    | null nonZeroVertices = []
    | not (hasEulerianPath graph) = []
    | otherwise = hierholzersAlgorithm graph startVertex
  where
    vertices = Map.keys graph
    nonZeroVertices = filter (\v -> degree graph v > 0) vertices
    oddDegreeVertices = filter (\v -> degree graph v `mod` 2 == 1) nonZeroVertices
    startVertex = case oddDegreeVertices of
        (v : _) -> v -- Eulerian path - start at an odd-degree vertex
        [] -> case nonZeroVertices of
            (v : _) -> v -- Eulerian circuit - start at a vertex with edges
            [] -> 0

-- | Check if graph has Eulerian path (0 or 2 vertices with odd degree and connected non-isolated vertices)
hasEulerianPath :: EdgeGraph -> Bool
hasEulerianPath graph =
    let vertices = Map.keys graph
        nonZeroVertices = filter (\v -> degree graph v > 0) vertices
        oddDegreeCount = length $ filter (\v -> degree graph v `mod` 2 == 1) nonZeroVertices
     in not (null nonZeroVertices)
            && (oddDegreeCount == 0 || oddDegreeCount == 2)
            && isConnectedForEuler graph nonZeroVertices

-- | Check if all non-zero-degree vertices belong to a single connected component
isConnectedForEuler :: EdgeGraph -> [Int] -> Bool
isConnectedForEuler _ [] = False
isConnectedForEuler graph nonZeroVertices@(start : _) =
    dfs Set.empty [start] == Set.fromList nonZeroVertices
  where
    dfs visited [] = visited
    dfs visited (current : stack)
        | current `Set.member` visited = dfs visited stack
        | otherwise =
            let visited' = Set.insert current visited
                neighbors = maybe [] Map.keys (Map.lookup current graph)
             in dfs visited' (neighbors ++ stack)

-- | Hierholzer's algorithm for finding an Eulerian path in forward order
hierholzersAlgorithm :: EdgeGraph -> Int -> [Int]
hierholzersAlgorithm graph start = findPath graph [start] []
  where
    findPath _ [] path = path
    findPath g stack@(current : rest) path =
        case findNeighbor g current of
            Nothing -> findPath g rest (current : path)
            Just neighbor ->
                let g' = removeEdge g current neighbor
                 in findPath g' (neighbor : stack) path

-- | Test cases matching the C and Zig implementations
testCases :: [([[Int]], String)]
testCases =
    [
        (
            [ [0, 1, 0, 0, 1]
            , [1, 0, 1, 1, 0]
            , [0, 1, 0, 1, 0]
            , [0, 1, 1, 0, 0]
            , [1, 0, 0, 0, 0]
            ]
        , "Test Case 1"
        )
    ,
        (
            [ [0, 1, 0, 1, 1]
            , [1, 0, 1, 0, 1]
            , [0, 1, 0, 1, 1]
            , [1, 0, 1, 0, 0]
            , [1, 1, 1, 0, 0]
            ]
        , "Test Case 2"
        )
    ,
        (
            [ [0, 1, 0, 0, 1]
            , [1, 0, 1, 1, 1]
            , [0, 1, 0, 1, 0]
            , [0, 1, 1, 0, 1]
            , [1, 1, 0, 1, 0]
            ]
        , "Test Case 3"
        )
    ,
        (
            [ [0, 0, 0, 0, 0]
            , [0, 0, 1, 1, 0]
            , [0, 1, 0, 1, 0]
            , [0, 1, 1, 0, 0]
            , [0, 0, 0, 0, 0]
            ]
        , "Test Case 4"
        )
    ,
        (
            [ [0, 1, 0, 0, 0]
            , [1, 0, 0, 0, 0]
            , [0, 0, 0, 1, 1]
            , [0, 0, 1, 0, 1]
            , [0, 0, 1, 1, 0]
            ]
        , "Test Case 5"
        )
    ]

-- | Test a single case
testCase :: ([[Int]], String) -> IO ()
testCase (matrix, name) = do
    putStrLn $ name ++ ":"
    let graph = createEdgeGraph matrix
    let path = findEulerianPath graph
    if null path
        then putStrLn "No Solution"
        else putStrLn $ intercalate " -> " (map show path)
    putStrLn ""

run :: IO ()
run = do
    putStrLn "Eulerian Path Finder"
    putStrLn "===================="
    mapM_ testCase testCases
