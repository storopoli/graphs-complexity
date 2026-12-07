module Algorithms17RecursionPalindrome where

import Data.Array (Array, listArray, (!))

{- | Check if a string is a palindrome recursively (exact character comparison).
Time complexity: O(n)
Space complexity: O(n) for the indexed array (recursion itself is tail-recursive)
-}
isPalindromeRecursive :: String -> Bool
isPalindromeRecursive str
    | n <= 1 = True
    | otherwise = isPalindromeHelper 0 (n - 1)
  where
    n = length str
    arr = listArray (0, n - 1) str :: Array Int Char

    isPalindromeHelper :: Int -> Int -> Bool
    isPalindromeHelper left right
        | left >= right = True -- Base case: all characters checked
        | arr ! left /= arr ! right = False -- Characters don't match
        | otherwise = isPalindromeHelper (left + 1) (right - 1) -- Move inward

{- | Alternative implementation using reverse.
Simple and linear-time for lists.
-}
isPalindrome :: String -> Bool
isPalindrome s = s == reverse s

-- | Test strings for palindrome checking (matching C and Zig)
testStrings :: [String]
testStrings =
    [ "radar"
    , "level"
    , "hello"
    , "racecar"
    , "madam"
    , "step on no pets"
    , ""
    , "abcba"
    , "not a palindrome"
    ]

-- | Test a single string with both implementations
testString :: String -> IO ()
testString str = do
    putStrLn $ "Testing: \"" ++ str ++ "\""
    putStrLn $ "Recursive result: " ++ if isPalindromeRecursive str then "It's a palindrome." else "It's not a palindrome."
    putStrLn $ "Reverse result: " ++ if isPalindrome str then "It's a palindrome." else "It's not a palindrome."
    putStrLn ""

run :: IO ()
run = do
    putStrLn "Palindrome Checker - Recursion vs Reverse"
    putStrLn "========================================="
    mapM_ testString testStrings
