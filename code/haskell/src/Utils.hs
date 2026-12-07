module Utils where

import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import qualified Data.Map as Map
import qualified Data.Set as Set
import System.CPUTime
import System.Random
import Text.Printf

-- | Graph represented as adjacency list
type Graph = Map.Map Int [Int]

-- | Create a graph from a list of edges
createGraph :: Int -> [(Int, Int)] -> Graph
createGraph numVertices =
    foldr addEdge initialGraph
  where
    initialGraph = Map.fromList [(i, []) | i <- [0 .. numVertices - 1]]
    addEdge (u, v) graph =
        Map.adjust (v :) u $ Map.adjust (u :) v graph

-- | Create a chain graph (0-1-2-...-N-1)
createChainGraph :: Int -> Graph
createChainGraph n = createGraph n [(i, i + 1) | i <- [0 .. n - 2]]

-- | Measure execution time of evaluating a pure value to normal form in seconds
timePure :: (NFData a) => a -> IO (a, Double)
timePure expr = do
    start <- getCPUTime
    result <- evaluate (force expr)
    end <- getCPUTime
    let time = fromIntegral (end - start) / 1e12
    return (result, time)

-- | Measure execution time of an action (forcing its result to normal form) in seconds
timeAction :: (NFData a) => IO a -> IO (a, Double)
timeAction action = do
    start <- getCPUTime
    result <- action >>= evaluate . force
    end <- getCPUTime
    let time = fromIntegral (end - start) / 1e12
    return (result, time)

-- | Generic test function for graph algorithms
testGraphAlgorithm ::
    -- | Algorithm name
    String ->
    -- | Graph algorithm function
    (Graph -> Int -> Set.Set Int) ->
    -- | List of sizes to test
    [Int] ->
    IO ()
testGraphAlgorithm algName graphFn = mapM_ testGraph
  where
    testGraph n = do
        graph <- evaluate (force (createChainGraph n))

        (visitedNodes, timeSpent) <- timePure (graphFn graph 0)

        printf "%s with N = %d\n" algName n
        printf "Visited %d nodes\n" (Set.size visitedNodes)
        printf "Time taken: %f seconds\n\n" timeSpent

-- | Check if a list is sorted in ascending order
isSorted :: (Ord a) => [a] -> Bool
isSorted [] = True
isSorted [_] = True
isSorted (x : y : xs) = x <= y && isSorted (y : xs)

-- | Generic test function for sorting algorithms
testSortingAlgorithm ::
    -- | Algorithm name
    String ->
    -- | Sorting function
    ([Int] -> [Int]) ->
    -- | List of sizes to test
    [Int] ->
    IO ()
testSortingAlgorithm algName sortFn = mapM_ testSort
  where
    testSort n = do
        let gen = mkStdGen 123 -- Fixed seed for reproducibility
        arr <- evaluate (force (take n $ randomRs (0, n - 1) gen))

        (sortedArr, timeSpent) <- timePure (sortFn arr)

        printf "%s with N = %d\n" algName n
        if isSorted sortedArr && length sortedArr == n
            then putStrLn "List is sorted."
            else putStrLn "List is NOT sorted."
        printf "Time taken: %f seconds\n\n" timeSpent
