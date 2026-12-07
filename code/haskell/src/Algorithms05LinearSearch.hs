{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}

module Algorithms05LinearSearch where

import Control.Exception (evaluate)
import Data.Array.Unboxed (UArray, bounds, listArray, (!))
import Text.Printf
import Utils (timePure)

{- | Perform linear search on an unboxed array.
Time complexity: O(n)
Space complexity: O(1)
-}
linearSearch ::
    -- | Array to search in
    UArray Int Int ->
    -- | Target value to search for
    Int ->
    -- | If found, Just index; otherwise, Nothing
    Maybe Int
linearSearch arr target = go left
  where
    (left, right) = bounds arr

    go !i
        | i > right = Nothing
        | arr ! i == target = Just i
        | otherwise = go (i + 1)

run :: IO ()
run = do
    let nValues = [1_000_000, 2_000_000, 4_000_000, 8_000_000, 16_000_000]
    mapM_ testLinearSearch nValues
  where
    testLinearSearch n = do
        arr <- evaluate (listArray (0, n - 1) [0 .. n - 1] :: UArray Int Int)
        let target = n - 1 -- Worst case: target at the end
        (result, timeSpent) <- timePure (linearSearch arr target)

        printf "Linear Search with N = %d\n" n
        case result of
            Just idx -> printf "Target found at index %d\n" idx
            Nothing -> putStrLn "Target not found"
        printf "Time taken: %f seconds\n\n" timeSpent
