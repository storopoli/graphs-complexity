{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Algorithms10SelectionSort where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.MArray (getElems, newListArray, readArray, writeArray)
import Data.Array.ST (STArray)
import Utils

{- | Perform Selection Sort on a list using an in-place mutable STArray.
Time complexity: O(n²)
Space complexity: O(n) for list-to-array conversion (O(1) auxiliary working space)
-}
selectionSort :: forall a. (Ord a) => [a] -> [a]
selectionSort [] = []
selectionSort [x] = [x]
selectionSort xs = runST (stSort xs)
  where
    stSort :: forall s. [a] -> ST s [a]
    stSort input = do
        let n = length input
        arr <- newListArray (0, n - 1) input :: ST s (STArray s Int a)
        let findMin :: Int -> Int -> a -> ST s Int
            findMin !j !minIdx minVal
                | j >= n = return minIdx
                | otherwise = do
                    val <- readArray arr j
                    if val < minVal
                        then findMin (j + 1) j val
                        else findMin (j + 1) minIdx minVal
        forM_ [0 .. n - 2] $ \i -> do
            vi <- readArray arr i
            minIdx <- findMin (i + 1) i vi
            when (minIdx /= i) $ do
                vm <- readArray arr minIdx
                writeArray arr i vm
                writeArray arr minIdx vi
        getElems arr

run :: IO ()
run = testSortingAlgorithm "Selection Sort" selectionSort [10_000, 20_000, 30_000, 40_000]
