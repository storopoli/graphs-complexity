{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}

module Algorithms06BinarySearch where

import Control.Exception (evaluate)
import Data.Array.Unboxed (UArray, bounds, listArray, (!))
import Text.Printf
import Utils (timePure)

{- | Perform binary search on a sorted unboxed array.
Time complexity: O(log n)
Space complexity: O(1)
-}
binarySearch ::
    -- | Sorted array to search in
    UArray Int Int ->
    -- | Target value to search for
    Int ->
    -- | If found, Just index; otherwise, Nothing
    Maybe Int
binarySearch arr target = binarySearchHelper left right
  where
    (left, right) = bounds arr

    binarySearchHelper !l !r
        | l > r = Nothing
        | otherwise =
            let mid = l + (r - l) `div` 2
             in case compare (arr ! mid) target of
                    EQ -> Just mid
                    LT -> binarySearchHelper (mid + 1) r
                    GT -> binarySearchHelper l (mid - 1)

run :: IO ()
run = do
    let nValues = [1_000_000, 2_000_000, 4_000_000, 8_000_000, 16_000_000]
    mapM_ testBinarySearch nValues
  where
    testBinarySearch n = do
        arr <- evaluate (listArray (0, n - 1) [0 .. n - 1] :: UArray Int Int)
        let target = n - 1 -- Worst case: target at the end
        (result, timeSpent) <- timePure (binarySearch arr target)

        printf "Binary Search with N = %d\n" n
        case result of
            Just idx -> printf "Target found at index %d\n" idx
            Nothing -> putStrLn "Target not found"
        printf "Time taken: %f seconds\n\n" timeSpent
