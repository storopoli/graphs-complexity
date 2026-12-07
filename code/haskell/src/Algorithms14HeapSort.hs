{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Algorithms14HeapSort where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.MArray (getElems, newListArray, readArray, writeArray)
import Data.Array.ST (STArray)
import Utils

{- | Perform Heap Sort on a list using an in-place mutable STArray.
Time complexity: O(n log n)
Space complexity: O(n) for list-to-array conversion (O(1) auxiliary working space)
-}
heapSort :: forall a. (Ord a) => [a] -> [a]
heapSort [] = []
heapSort [x] = [x]
heapSort list = runST (stSort list)
  where
    stSort :: forall s. [a] -> ST s [a]
    stSort input = do
        let n = length input
        heap <- newListArray (0, n - 1) input :: ST s (STArray s Int a)
        let heapifyDown :: Int -> Int -> ST s ()
            heapifyDown !heapSize !pos = do
                val <- readArray heap pos
                let left = 2 * pos + 1
                    right = 2 * pos + 2
                (largest1, val1) <-
                    if left < heapSize
                        then do
                            lv <- readArray heap left
                            return $ if lv > val then (left, lv) else (pos, val)
                        else return (pos, val)
                (largest2, val2) <-
                    if right < heapSize
                        then do
                            rv <- readArray heap right
                            return $ if rv > val1 then (right, rv) else (largest1, val1)
                        else return (largest1, val1)
                when (largest2 /= pos) $ do
                    writeArray heap pos val2
                    writeArray heap largest2 val
                    heapifyDown heapSize largest2
            lastParent = n `div` 2 - 1
        -- Build max heap
        forM_ [lastParent, lastParent - 1 .. 0] $ heapifyDown n
        -- Extract elements one by one to the end of the array
        forM_ [n - 1, n - 2 .. 1] $ \i -> do
            top <- readArray heap 0
            endVal <- readArray heap i
            writeArray heap 0 endVal
            writeArray heap i top
            heapifyDown i 0
        getElems heap

run :: IO ()
run = testSortingAlgorithm "Heap Sort" heapSort [100_000, 200_000, 400_000, 800_000]
