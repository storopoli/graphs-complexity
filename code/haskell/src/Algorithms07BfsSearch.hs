{-# LANGUAGE NumericUnderscores #-}

module Algorithms07BfsSearch where

import qualified Data.List as List
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Utils

{- | Breadth-First Search algorithm.
Marks vertices visited upon enqueueing to bound queue size to O(V).
Time complexity: O((V + E) log V) using Data.Map / Data.Set
Space complexity: O(V)
-}
bfs :: Graph -> Int -> Set.Set Int
bfs graph startVertex
    | Map.notMember startVertex graph = Set.empty
    | otherwise = bfsHelper (Seq.singleton startVertex) (Set.singleton startVertex)
  where
    bfsHelper queue visited =
        case Seq.viewl queue of
            Seq.EmptyL -> visited
            current Seq.:< rest ->
                let neighbors = fromMaybe [] (Map.lookup current graph)
                    (newQueue, newVisited) = List.foldl' enqueueIfUnvisited (rest, visited) neighbors
                 in bfsHelper newQueue newVisited

    enqueueIfUnvisited (q, vis) neighbor
        | neighbor `Set.member` vis = (q, vis)
        | otherwise = (q Seq.|> neighbor, Set.insert neighbor vis)

run :: IO ()
run = testGraphAlgorithm "BFS" bfs [1_000, 5_000, 10_000, 20_000, 50_000]
