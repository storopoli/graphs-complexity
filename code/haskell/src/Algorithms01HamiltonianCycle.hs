module Algorithms01HamiltonianCycle where

import Data.Array (Array, bounds, listArray, (!))
import qualified Data.IntSet as IntSet

-- | Graph represented as adjacency matrix
type AdjMatrix = Array (Int, Int) Int

-- | Create adjacency matrix from list of lists in O(N^2) time
createAdjMatrix :: [[Int]] -> AdjMatrix
createAdjMatrix matrix =
    let n = length matrix
     in listArray ((0, 0), (n - 1, n - 1)) (concat matrix)

-- | Get number of vertices in the graph
graphSize :: AdjMatrix -> Int
graphSize arr =
    let ((r0, _), (r1, _)) = bounds arr
     in if r1 < r0 then 0 else r1 - r0 + 1

{- | Find Hamiltonian cycle using backtracking.
Time complexity: O(N!)
Space complexity: O(N)
-}
findHamiltonianCycle :: AdjMatrix -> Maybe [Int]
findHamiltonianCycle graph
    | n < 3 = Nothing
    | otherwise = reverse <$> hamiltonianUtil [0] (IntSet.singleton 0) 1
  where
    n = graphSize graph

    hamiltonianUtil :: [Int] -> IntSet.IntSet -> Int -> Maybe [Int]
    hamiltonianUtil [] _ _ = Nothing
    hamiltonianUtil revPath@(prev : _) visited pos
        | pos == n =
            if graph ! (prev, 0) == 1
                then Just revPath
                else Nothing
        | otherwise = tryVertices [1 .. n - 1]
      where
        tryVertices [] = Nothing
        tryVertices (v : vs)
            | graph ! (prev, v) == 1 && v `IntSet.notMember` visited =
                case hamiltonianUtil (v : revPath) (IntSet.insert v visited) (pos + 1) of
                    Just result -> Just result
                    Nothing -> tryVertices vs
            | otherwise = tryVertices vs

-- | Test cases from C implementation
testCases :: [([[Int]], String)]
testCases =
    [
        (
            [ [0, 1, 0, 1, 0]
            , [1, 0, 1, 1, 1]
            , [0, 1, 0, 0, 1]
            , [1, 1, 0, 0, 1]
            , [0, 1, 1, 1, 0]
            ]
        , "Test Case 1"
        )
    ,
        (
            [ [0, 1, 0, 1, 0]
            , [1, 0, 1, 1, 1]
            , [0, 1, 0, 0, 1]
            , [1, 1, 0, 0, 0]
            , [0, 1, 1, 0, 0]
            ]
        , "Test Case 2"
        )
    ]

-- | Test a single case
testCase :: ([[Int]], String) -> IO ()
testCase (matrix, name) = do
    putStrLn $ name ++ ":"
    let graph = createAdjMatrix matrix
    case findHamiltonianCycle graph of
        Nothing -> putStrLn "Solution does not exist"
        Just hamiltonianPath -> do
            let cycleNodes = case hamiltonianPath of
                    [] -> []
                    (firstVertex : _) -> hamiltonianPath ++ [firstVertex]
            putStrLn $ "Solution Exists: " ++ unwords (map show cycleNodes)
    putStrLn ""

run :: IO ()
run = do
    putStrLn "Hamiltonian Cycle Finder"
    putStrLn "========================"
    mapM_ testCase testCases
