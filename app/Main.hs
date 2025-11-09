module Main (main) where

import Algorithms
import Control.Monad (when)
import Control.Parallel.Strategies (parBuffer, rseq, using, withStrategy)
import Data.Foldable (for_)
import Data.Maybe (catMaybes)
import Graph
import System.Process

main :: IO ()
main = do
    let filteredGraphs =
            withStrategy (parBuffer 200 rseq) $
                fmap (\graph -> if isConnected graph && onlyOddCyclesPerEdge graph then Just graph else Nothing) (concatMap allGraphs ([2 .. 10]))
    let graphs = catMaybes filteredGraphs
    -- graphs <- replicateM 20 (erdos 8 0.25)
    _ <- system "rm -r out/*"
    for_ (zip [0 ..] graphs) \(i, graph) -> do
        when (i `mod` 100 == 0) $ putStrLn $ "graph(" <> show i <> ")"
        when (not (isEulerian graph)) do
            putStrLn $ "Creating graph: " <> show i <> ": cycles: " <> show (cycles graph) <> ", eulerian: " <> show (isEulerian graph)
            writePNGToFile graph ("out/graph" <> show i <> ".png")
            error "OMG COUNTEREXAMPLE"
