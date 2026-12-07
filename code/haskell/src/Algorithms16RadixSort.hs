{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Algorithms16RadixSort where

import Control.Monad (forM_)
import Control.Monad.ST (ST, runST)
import Data.Array.MArray (getElems, newArray, newArray_, readArray, writeArray)
import Data.Array.ST (STArray, STUArray)
import qualified Data.List as List
import Utils

-- | Base for radix sort (decimal)
base :: Int
base = 10

{- | Radix Sort implementation using counting sort for each digit.
Handles negative and non-negative values safely via Integer magnitude keys.
Time complexity: O(d * (n + b)) where d is number of digits, b is base
Space complexity: O(n + b)
-}
radixSort :: forall a. (Enum a) => [a] -> [a]
radixSort [] = []
radixSort arr =
    let (negatives, nonNegatives) = List.partition (\x -> fromEnum x < 0) arr
        sortedNegatives = reverse $ radixSortNonNeg (abs . toInteger . fromEnum) (reverse negatives)
        sortedNonNegatives = radixSortNonNeg (toInteger . fromEnum) nonNegatives
     in sortedNegatives ++ sortedNonNegatives

-- | LSD radix sort for elements mapped to non-negative Integer keys
radixSortNonNeg :: forall a. (a -> Integer) -> [a] -> [a]
radixSortNonNeg _ [] = []
radixSortNonNeg keyFn arr =
    let maxVal = maximum (map keyFn arr)
        exps = takeWhile (\e -> e == 1 || maxVal `div` e > 0) (iterate (* toInteger base) 1)
     in List.foldl' (countingSortByDigit keyFn) arr exps

-- | Counting sort for a specific digit position
countingSortByDigit :: forall a. (a -> Integer) -> [a] -> Integer -> [a]
countingSortByDigit _ [] _ = []
countingSortByDigit keyFn arr expVal = runST $ do
    let n = length arr
        baseInteger = toInteger base

    -- Create count array for base 10
    count <- newArray (0, base - 1) 0 :: ST s (STUArray s Int Int)

    -- Count occurrences of each digit
    forM_ arr $ \x -> do
        let digit = fromInteger ((keyFn x `div` expVal) `mod` baseInteger)
        oldCount <- readArray count digit
        writeArray count digit (oldCount + 1)

    -- Convert to cumulative counts
    forM_ [1 .. base - 1] $ \i -> do
        prevCount <- readArray count (i - 1)
        currCount <- readArray count i
        writeArray count i (prevCount + currCount)

    -- Create uninitialized output array (every slot is written before reading)
    output <- newArray_ (0, n - 1) :: ST s (STArray s Int a)

    -- Build output array (traverse in reverse for stability)
    forM_ (reverse arr) $ \x -> do
        let digit = fromInteger ((keyFn x `div` expVal) `mod` baseInteger)
        pos <- readArray count digit
        writeArray output (pos - 1) x
        writeArray count digit (pos - 1)

    getElems output

run :: IO ()
run = testSortingAlgorithm "Radix Sort" radixSort [100_000, 200_000, 400_000, 800_000]
