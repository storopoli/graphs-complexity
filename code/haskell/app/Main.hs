module Main (main) where

import qualified Algorithms01EulerianPath
import qualified Algorithms01HamiltonianCycle
import qualified Algorithms02TreeDetection
import qualified Algorithms03SubsetSum
import qualified Algorithms04Knapsack
import qualified Algorithms05LinearSearch
import qualified Algorithms06BinarySearch
import qualified Algorithms07BfsSearch
import qualified Algorithms08DfsSearch
import qualified Algorithms09BubbleSort
import qualified Algorithms10SelectionSort
import qualified Algorithms11InsertionSort
import qualified Algorithms12MergeSort
import qualified Algorithms13QuickSort
import qualified Algorithms14HeapSort
import qualified Algorithms15CountingSort
import qualified Algorithms16RadixSort
import qualified Algorithms17RecursionPalindrome
import qualified Algorithms18DivideAndConquerPower
import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.List (sortBy)
import Data.Ord (comparing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Printf

-- | Algorithm registry with number, name, and IO action
data Algorithm = Algorithm Int String (IO ())

algNumber :: Algorithm -> Int
algNumber (Algorithm num _ _) = num

-- | Complete list of implemented algorithms
algorithms :: [Algorithm]
algorithms =
    sortBy
        (comparing algNumber)
        [ Algorithm 1 "Eulerian Path" Algorithms01EulerianPath.run
        , Algorithm 1 "Hamiltonian Cycle" Algorithms01HamiltonianCycle.run
        , Algorithm 2 "Tree Detection" Algorithms02TreeDetection.run
        , Algorithm 3 "Subset Sum" Algorithms03SubsetSum.run
        , Algorithm 4 "Knapsack" Algorithms04Knapsack.run
        , Algorithm 5 "Linear Search" Algorithms05LinearSearch.run
        , Algorithm 6 "Binary Search" Algorithms06BinarySearch.run
        , Algorithm 7 "BFS Search" Algorithms07BfsSearch.run
        , Algorithm 8 "DFS Search" Algorithms08DfsSearch.run
        , Algorithm 9 "Bubble Sort" Algorithms09BubbleSort.run
        , Algorithm 10 "Selection Sort" Algorithms10SelectionSort.run
        , Algorithm 11 "Insertion Sort" Algorithms11InsertionSort.run
        , Algorithm 12 "Merge Sort" Algorithms12MergeSort.run
        , Algorithm 13 "Quick Sort" Algorithms13QuickSort.run
        , Algorithm 14 "Heap Sort" Algorithms14HeapSort.run
        , Algorithm 15 "Counting Sort" Algorithms15CountingSort.run
        , Algorithm 16 "Radix Sort" Algorithms16RadixSort.run
        , Algorithm 17 "Recursion Palindrome" Algorithms17RecursionPalindrome.run
        , Algorithm 18 "Divide & Conquer Power" Algorithms18DivideAndConquerPower.run
        ]

-- | Catch synchronous exceptions when running an algorithm
trySome :: IO a -> IO (Either SomeException a)
trySome = try

-- | Run a single algorithm
runAlgorithm :: Algorithm -> IO Bool
runAlgorithm (Algorithm num name action) = do
    printf "\n🔹 Running Algorithm %02d: %s\n" num name
    printf "════════════════════════════════════════════════════════\n"
    result <- trySome action
    case result of
        Left e -> do
            printf "❌ Error running Algorithm %02d (%s): %s\n" num name (show e)
            return False
        Right () -> do
            printf "✅ Algorithm %02d completed successfully\n" num
            return True

-- | Run a list of algorithms and fail if any errors occurred
runAlgorithms :: [Algorithm] -> IO ()
runAlgorithms algs = do
    results <- mapM runAlgorithm algs
    unless (and results) exitFailure

-- | Run all algorithms
runAllAlgorithms :: IO ()
runAllAlgorithms = do
    printf "\n🚀 Running All Haskell Algorithms (%d total)\n" (length algorithms)
    printf "════════════════════════════════════════════════════════\n"
    runAlgorithms algorithms
    printf "\n🎉 All algorithms completed!\n"

-- | Find algorithms by number (can return multiple for special cases)
findAlgorithms :: Int -> [Algorithm]
findAlgorithms n = filter (\alg -> algNumber alg == n) algorithms

-- | Show help message
showHelp :: IO ()
showHelp = do
    putStrLn "\nHaskell Algorithms Runner"
    putStrLn "========================="
    putStrLn "Usage:"
    putStrLn "  cabal run graphs-complexity              - Show this help"
    putStrLn "  cabal run graphs-complexity -- all       - Run all algorithms"
    putStrLn "  cabal run graphs-complexity -- <number>  - Run specific algorithm by number"
    putStrLn ""
    putStrLn "Available algorithms:"
    mapM_ showAlgorithm algorithms
    putStrLn ""
  where
    showAlgorithm (Algorithm num name _) =
        printf "  %02d - %s\n" num name

-- | Parse command line arguments
parseArgs :: [String] -> IO ()
parseArgs [] = showHelp
parseArgs ["help"] = showHelp
parseArgs ["--help"] = showHelp
parseArgs ["-h"] = showHelp
parseArgs ["all"] = runAllAlgorithms
parseArgs [numberStr] =
    case reads numberStr of
        [(num, "")] ->
            case findAlgorithms num of
                [] -> do
                    printf "❌ Algorithm %d not found.\n" num
                    showHelp
                    exitFailure
                algs -> runAlgorithms algs
        _ -> do
            putStrLn "❌ Invalid argument. Please provide a number or 'all'."
            showHelp
            exitFailure
parseArgs args = do
    printf "❌ Too many arguments: %s\n" (unwords args)
    showHelp
    exitFailure

main :: IO ()
main = do
    args <- getArgs
    parseArgs args
