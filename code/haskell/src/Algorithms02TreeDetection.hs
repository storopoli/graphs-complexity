module Algorithms02TreeDetection where

import Control.Monad (foldM)
import Data.Array (Array, bounds, listArray, (!))
import qualified Data.IntSet as IntSet

-- | Graph represented as adjacency matrix
type AdjMatrix = Array (Int, Int) Int

-- | Create adjacency matrix from list of lists in O(V^2) time
createAdjMatrix :: [[Int]] -> AdjMatrix
createAdjMatrix matrix =
    let n = length matrix
     in listArray ((0, 0), (n - 1, n - 1)) (concat matrix)

-- | Get number of vertices in the graph
graphSize :: AdjMatrix -> Int
graphSize arr =
    let ((r0, _), (r1, _)) = bounds arr
     in if r1 < r0 then 0 else r1 - r0 + 1

{- | Single-pass DFS checking for cycles while threading visited vertices.
Returns Nothing if a cycle is detected, or Just visitedSet otherwise.
Time complexity: O(V^2) due to adjacency matrix
Space complexity: O(V)
-}
dfsAcyclic :: AdjMatrix -> Int -> Int -> IntSet.IntSet -> Maybe IntSet.IntSet
dfsAcyclic graph vertex parent visited =
    foldM visitNeighbor newVisited neighbors
  where
    n = graphSize graph
    newVisited = IntSet.insert vertex visited
    neighbors = [i | i <- [0 .. n - 1], graph ! (vertex, i) /= 0]

    visitNeighbor vis neighbor
        | neighbor `IntSet.notMember` vis = dfsAcyclic graph neighbor vertex vis
        | neighbor /= parent = Nothing -- Cycle detected (back edge to non-parent)
        | otherwise = Just vis

{- | Check if a graph is a tree.
A graph is a tree if it is non-empty, connected, and has no cycles.
Time complexity: O(V^2) due to adjacency matrix
Space complexity: O(V)
-}
isTree :: AdjMatrix -> Bool
isTree graph
    | n == 0 = False
    | otherwise =
        case dfsAcyclic graph 0 (-1) IntSet.empty of
            Nothing -> False
            Just visited -> IntSet.size visited == n
  where
    n = graphSize graph

-- | Test cases matching the C and Zig implementations
testCases :: [([[Int]], String)]
testCases =
    [
        (
            [ [0, 1, 0, 1, 0]
            , [1, 0, 1, 0, 0]
            , [0, 1, 0, 0, 0]
            , [1, 0, 0, 0, 1]
            , [0, 0, 0, 1, 0]
            ]
        , "Test Case 1 (Tree)"
        )
    ,
        (
            [ [0, 1, 0, 1, 0]
            , [1, 0, 1, 1, 1]
            , [0, 1, 0, 0, 1]
            , [1, 1, 0, 0, 1]
            , [0, 1, 1, 1, 0]
            ]
        , "Test Case 2 (Not Tree - Cycle)"
        )
    ,
        (
            [ [0, 1, 0, 0, 0]
            , [1, 0, 1, 0, 0]
            , [0, 1, 0, 0, 0]
            , [0, 0, 0, 0, 1]
            , [0, 0, 0, 1, 0]
            ]
        , "Test Case 3 (Not Tree - Disconnected)"
        )
    ]

-- | Test a single case
testCase :: ([[Int]], String) -> IO ()
testCase (matrix, name) = do
    putStrLn $ name ++ ":"
    let graph = createAdjMatrix matrix
    let result = isTree graph
    putStrLn $ "Is Tree? " ++ if result then "1" else "0"
    putStrLn ""

run :: IO ()
run = do
    putStrLn "Tree Detection Algorithm"
    putStrLn "========================"
    mapM_ testCase testCases
