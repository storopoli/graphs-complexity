{-# LANGUAGE NumericUnderscores #-}

module Algorithms08DfsSearch where

import qualified Data.List as List
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Utils

{- | Iterative Depth-First Search algorithm using an explicit stack.
Time complexity: O((V + E) log V) using Data.Map / Data.Set
Space complexity: O(V)
-}
dfs :: Graph -> Int -> Set.Set Int
dfs graph startVertex
    | Map.notMember startVertex graph = Set.empty
    | otherwise = dfsHelper [startVertex] (Set.singleton startVertex)
  where
    dfsHelper [] visited = visited
    dfsHelper (current : stack) visited =
        let neighbors = fromMaybe [] (Map.lookup current graph)
            (newStack, newVisited) = List.foldl' pushIfUnvisited (stack, visited) neighbors
         in dfsHelper newStack newVisited

    pushIfUnvisited (stk, vis) neighbor
        | neighbor `Set.member` vis = (stk, vis)
        | otherwise = (neighbor : stk, Set.insert neighbor vis)

run :: IO ()
run = testGraphAlgorithm "DFS" dfs [1_000, 5_000, 10_000, 20_000, 50_000]
