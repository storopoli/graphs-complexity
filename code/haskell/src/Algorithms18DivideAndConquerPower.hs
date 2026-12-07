{-# LANGUAGE BangPatterns #-}

module Algorithms18DivideAndConquerPower where

import Text.Printf
import Utils (timePure)

{- | Calculate x raised to the power n using divide and conquer.
Time complexity: O(log |n|)
Space complexity: O(log |n|) due to recursion stack
-}
power :: Double -> Int -> Double
power x n = powerInteger x (toInteger n)
  where
    powerInteger _ 0 = 1.0
    powerInteger base expN
        | expN < 0 = powerInteger (1.0 / base) (-expN)
        | even expN = let half = powerInteger base (expN `div` 2) in half * half
        | otherwise = base * powerInteger base (expN - 1)

{- | Naive tail-recursive power calculation for comparison.
Time complexity: O(|n|)
Space complexity: O(1) due to strict tail recursion
-}
powerNaive :: Double -> Int -> Double
powerNaive x n =
    let expN = toInteger n
     in if expN < 0
            then go (1.0 / x) (-expN) 1.0
            else go x expN 1.0
  where
    go _ 0 !acc = acc
    go base k !acc = go base (k - 1) (acc * base)

-- | Test power calculation with timing
testPower :: Double -> Int -> IO ()
testPower x n = do
    printf "Calculating %.1f^%d\n" x n

    (result1, time1) <- timePure (power x n)
    printf "Divide & Conquer - Result: %e, Time: %f seconds\n" result1 time1

    (result2, time2) <- timePure (powerNaive x n)
    printf "Naive Iterative  - Result: %e, Time: %f seconds\n" result2 time2

    putStrLn ""

run :: IO ()
run = do
    putStrLn "Power Calculation - Divide and Conquer vs Naive"
    putStrLn "==============================================="
    let x = 2.0
    let nValues = [10, 20, 40, 80, 160, 320, 640]
    mapM_ (testPower x) nValues
