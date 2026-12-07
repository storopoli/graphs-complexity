{-# LANGUAGE NumericUnderscores #-}

module Algorithms12MergeSort where

import Utils

{- | Merge two sorted lists.
Time complexity: O(n)
Space complexity: O(n)
-}
merge ::
    (Ord a) =>
    -- | First sorted list
    [a] ->
    -- | Second sorted list
    [a] ->
    -- | Merged sorted list
    [a]
merge [] ys = ys
merge xs [] = xs
merge (x : xs) (y : ys)
    | x <= y = x : merge xs (y : ys)
    | otherwise = y : merge (x : xs) ys

{- | Perform Merge Sort on a list (tracking length to avoid repeated length traversals).
Time complexity: O(n log n)
Space complexity: O(n)
-}
mergeSort ::
    (Ord a) =>
    -- | List to sort
    [a] ->
    -- | Sorted list
    [a]
mergeSort xs = go (length xs) xs
  where
    go _ [] = []
    go _ [x] = [x]
    go n ys = merge (go mid left) (go (n - mid) right)
      where
        mid = n `div` 2
        (left, right) = splitAt mid ys

run :: IO ()
run = testSortingAlgorithm "Merge Sort" mergeSort [100_000, 200_000, 400_000, 800_000]
