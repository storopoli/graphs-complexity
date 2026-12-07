{-# LANGUAGE NumericUnderscores #-}

module Algorithms13QuickSort where

import Data.List (partition)
import Utils

{- | Perform Quick Sort on a list using single-pass partitioning and an accumulator.
Average time complexity: O(n log n)
Worst case time complexity: O(n²)
Space complexity: O(n) due to immutable list partitioning
-}
quickSort ::
    (Ord a) =>
    -- | The list to sort
    [a] ->
    -- | The sorted list
    [a]
quickSort ys = go ys []
  where
    go [] acc = acc
    go [x] acc = x : acc
    go (pivot : xs) acc = go smaller (pivot : go larger acc)
      where
        (smaller, larger) = partition (<= pivot) xs

run :: IO ()
run = testSortingAlgorithm "Quick Sort" quickSort [100_000, 200_000, 400_000, 800_000]
