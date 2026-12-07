{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Algorithms09BubbleSort where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.MArray (getElems, newListArray, readArray, writeArray)
import Data.Array.ST (STArray)
import Data.STRef (newSTRef, readSTRef, writeSTRef)
import Utils

{- | Perform Bubble Sort on a list using an in-place mutable STArray with early exit.
Best case time complexity: O(n) (already sorted)
Average / worst case time complexity: O(n²)
Space complexity: O(n) for list-to-array conversion (O(1) auxiliary working space)
-}
bubbleSort :: forall a. (Ord a) => [a] -> [a]
bubbleSort [] = []
bubbleSort [x] = [x]
bubbleSort xs = runST (stSort xs)
  where
    stSort :: forall s. [a] -> ST s [a]
    stSort input = do
        let n = length input
        arr <- newListArray (0, n - 1) input :: ST s (STArray s Int a)
        let pass :: Int -> ST s ()
            pass i
                | i >= n - 1 = return ()
                | otherwise = do
                    swappedRef <- newSTRef False
                    forM_ [0 .. n - i - 2] $ \j -> do
                        a <- readArray arr j
                        b <- readArray arr (j + 1)
                        when (a > b) $ do
                            writeArray arr j b
                            writeArray arr (j + 1) a
                            writeSTRef swappedRef True
                    swapped <- readSTRef swappedRef
                    when swapped $ pass (i + 1)
        pass 0
        getElems arr

run :: IO ()
run = testSortingAlgorithm "Bubble Sort" bubbleSort [10_000, 20_000, 30_000, 40_000]
