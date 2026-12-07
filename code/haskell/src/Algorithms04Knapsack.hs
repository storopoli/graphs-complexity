module Algorithms04Knapsack where

{- | Solve the 0/1 Knapsack problem using brute force.
Time complexity: O(2^n)
Space complexity: O(n) due to recursion depth
-}
knapsack ::
    -- | Remaining capacity of the knapsack
    Int ->
    -- | Weights of the items
    [Int] ->
    -- | Values of the items
    [Int] ->
    -- | Number of items remaining to consider
    Int ->
    -- | Maximum value that can be obtained with the given capacity
    Int
knapsack capacity weights values n
    | capacity < 0 || n <= 0 = 0
    | otherwise = go capacity (take n (zip weights values))
  where
    go _ [] = 0
    go w ((wt, val) : rest)
        | wt > w = go w rest
        | otherwise = max (val + go (w - wt) rest) (go w rest)

run :: IO ()
run = do
    let values = [60, 100, 120] -- Values of the items
    let weights = [10, 20, 30] -- Weights of the items
    let w = 50 -- Maximum capacity of the knapsack
    let n = length values -- Number of items
    let maxValue = knapsack w weights values n

    putStrLn $ "Maximum value that can be carried: " ++ show maxValue
