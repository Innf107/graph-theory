{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

module Algorithms where

import Graph

import Control.Monad (guard, when)
import Control.Monad.ST (runST)
import Data.Foldable (for_)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector.Generic.Mutable qualified as Mutable
import Data.Vector.Internal.Check (HasCallStack)
import Data.Vector.Unboxed qualified as Unboxed
import Debug.Trace (trace)

isConnected :: Graph -> Bool
isConnected graph = runST do
    visited :: Unboxed.MVector _ Bool <- Mutable.replicate (size graph) False
    let go vertex = do
            Mutable.write visited vertex True
            for_ (neighbors graph vertex) \neighbor -> do
                visitedAlready <- Mutable.read visited neighbor
                when (not visitedAlready) do
                    go neighbor
    go 0
    Unboxed.all id <$> Unboxed.unsafeFreeze visited

cyclesContainingVertex :: (HasCallStack) => Graph -> Int -> [Set Edge]
cyclesContainingVertex graph startVertex = do
    initialNeighbor <- neighbors graph startVertex
    go [(startVertex, initialNeighbor)] (Set.fromList [startVertex]) initialNeighbor startVertex
  where
    go currentPath verticesOnThisPath vertex last = do
        neighbor <- neighbors graph vertex
        guard (neighbor /= last)

        if (neighbor `Set.member` verticesOnThisPath)
            then
                pure (Set.fromList (vertex <-> neighbor : collapseCycle neighbor currentPath))
            else do
                go ((vertex, neighbor) : currentPath) (Set.insert vertex verticesOnThisPath) neighbor vertex
    collapseCycle firstVertex edges = case edges of
        (u, v) : rest
            | u == firstVertex -> [u <-> v]
            | otherwise -> (u <-> v) : collapseCycle firstVertex rest
        [] -> error "trying to collapse a path that is not a cycle"

cycles :: Graph -> Set (Set Edge)
cycles graph = Set.unions (fmap (Set.fromList . cyclesContainingVertex graph) (vertices graph))

numberOfCyclesPerEdge :: Graph -> HashMap Edge Int
numberOfCyclesPerEdge graph = go mempty (Set.toList (cycles graph))
  where
    go cyclesPerEdge (cycle : rest) = do
        let insertCycleForEdge cyclesPerEdge edge =
                HashMap.alter
                    ( \case
                        Nothing -> Just 1
                        Just x -> Just (x + 1)
                    )
                    edge
                    cyclesPerEdge
        go (foldl' insertCycleForEdge cyclesPerEdge cycle) rest
    go cyclesPerEdge [] = cyclesPerEdge

onlyOddCyclesPerEdge :: Graph -> Bool
onlyOddCyclesPerEdge graph = do
    let cycleCounts = numberOfCyclesPerEdge graph
    all (\edge -> case HashMap.lookup edge cycleCounts of Nothing -> False; Just cycleCount -> odd cycleCount) (edges graph)
