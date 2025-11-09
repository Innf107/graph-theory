{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

module Graph (
    Graph,
    Edge,
    makeEdge,
    (<->),
    edgeIncidentTo,
    size,
    generate,
    generateM,
    empty,
    complete,
    allGraphs,
    erdos,
    hasEdge,
    addEdge,
    vertices,
    edges,
    degree,
    isEulerian,
    toGraphViz,
    writePNGToFile,
    neighbors,
) where

import Data.Text (Text)
import Data.Text qualified as Text

import Control.Monad (guard, when)
import Control.Monad.ST.Strict (runST)
import Control.Parallel.Strategies (NFData)
import Data.Foldable (for_)
import Data.Hashable (Hashable)
import Data.Maybe (mapMaybe)
import Data.Traversable (for)
import Data.Vector qualified as Boxed
import Data.Vector.Generic ((!))
import Data.Vector.Generic qualified as Vector
import Data.Vector.Generic.Mutable qualified as Mutable
import Data.Vector.Unboxed qualified as Unboxed
import GHC.Generics (Generic)
import GHC.Stack (HasCallStack)
import System.Process qualified as Process
import System.Random (randomRIO)

data Edge = MkEdge {lowerVertex :: Int, higherVertex :: Int}
    deriving (Eq, Ord, Generic)
instance Hashable Edge

instance Show Edge where
    show (MkEdge u v) = show u <> " <-> " <> show v

makeEdge :: Int -> Int -> Edge
makeEdge u v
    | u > v = MkEdge v u
    | otherwise = MkEdge u v

(<->) :: Int -> Int -> Edge
(<->) = makeEdge
infix 9 <->

edgeIncidentTo :: Edge -> Int -> Bool
edgeIncidentTo edge vertex = edge.lowerVertex == vertex || edge.higherVertex == vertex

{- | Graphs represented as both symmetric adjacency matrices and (lazily created)
adjacency lists
-}
data Graph = MkGraph
    { adjacencyMatrix :: !(Boxed.Vector (Unboxed.Vector Bool))
    , degrees :: ~(Unboxed.Vector Int)
    , adjacencyList :: ~(Boxed.Vector [Int])
    }
    
generate :: Int -> (Int -> Int -> Bool) -> Graph
generate size createEdge = do
    let adjacencyMatrix = Vector.generate size (\i -> Vector.generate (i + 1) (\j -> if i == j then False else createEdge i j))
    let ~(degrees, adjacencyList) = buildAdjacencyList adjacencyMatrix
    MkGraph{adjacencyMatrix, degrees, adjacencyList}

generateM :: (Monad m) => Int -> (Int -> Int -> m Bool) -> m Graph
generateM size createEdge = do
    adjacencyMatrix <- (Vector.generateM size (\i -> Vector.generateM (i + 1) (\j -> if i == j then pure False else createEdge i j)))
    let ~(degrees, adjacencyList) = buildAdjacencyList adjacencyMatrix
    pure $ MkGraph{adjacencyMatrix, degrees, adjacencyList}

empty :: Int -> Graph
empty size = generate size (\_ _ -> False)

complete :: Int -> Graph
complete size = generate size (\_ _ -> True)

allGraphs :: Int -> [Graph]
allGraphs size = generateM size (\_ _ -> [False, True])

erdos :: Int -> Double -> IO Graph
erdos size edgeProbability = generateM size (\_ _ -> (< edgeProbability) <$> randomRIO (0, 1))

buildAdjacencyList :: (Boxed.Vector (Unboxed.Vector Bool)) -> (Unboxed.Vector Int, Boxed.Vector [Int])
buildAdjacencyList adjacencyMatrix = runST do
    degrees <- Mutable.replicate (length adjacencyMatrix) 0
    adjacencyList <- Mutable.replicate (length adjacencyMatrix) []

    for_ [0 .. length adjacencyMatrix - 1] \i -> do
        for_ [0 .. i] \j -> do
            when (adjacencyMatrix ! i ! j) do
                Mutable.modify degrees (+ 1) i
                Mutable.modify degrees (+ 1) j
                Mutable.modify adjacencyList (j :) i
                Mutable.modify adjacencyList (i :) j

    degrees <- Vector.unsafeFreeze degrees
    adjacencyList <- Vector.unsafeFreeze adjacencyList
    pure (degrees, adjacencyList)

size :: Graph -> Int
size graph = Vector.length graph.adjacencyMatrix

hasEdge :: (HasCallStack) => Edge -> Graph -> Bool
hasEdge (MkEdge u v) graph = graph.adjacencyMatrix ! v ! u

addEdge :: (HasCallStack) => Edge -> Graph -> Graph
addEdge (MkEdge u v) graph@MkGraph{adjacencyMatrix, degrees, adjacencyList}
    | u == v = error $ "Trying to add a loop at vertex " <> show u
    | adjacencyMatrix ! u ! v = graph
    | otherwise =
        MkGraph
            { adjacencyMatrix =
                Vector.update
                    adjacencyMatrix
                    -- In our representation edges move from the larger to the smaller vertex
                    (Vector.fromList [(v, Vector.update (adjacencyMatrix ! v) (Vector.fromList [(u, True)]))])
            , degrees = Vector.update degrees (Vector.fromList [(u, degrees ! u + 1), (v, degrees ! v + 1)])
            , adjacencyList =
                Vector.update
                    adjacencyList
                    ( Vector.fromList
                        [ (u, v : adjacencyList ! u)
                        , (v, v : adjacencyList ! v)
                        ]
                    )
            }

vertices :: Graph -> [Int]
vertices graph = [0 .. size graph - 1]

edges :: Graph -> [Edge]
edges graph = do
    u <- vertices graph
    v <- graph.adjacencyList ! u
    -- We enforce an ordering on the edges to ensure we don't double-count them
    guard (v > 0)

    pure (makeEdge u v)

neighbors :: Graph -> Int -> [Int]
neighbors graph v = graph.adjacencyList ! v

degree :: Graph -> Int -> Int
degree graph v = graph.degrees ! v

isEulerian :: Graph -> Bool
isEulerian graph = all (\vertex -> even (degree graph vertex) && degree graph vertex /= 0) (vertices graph)

toGraphViz :: Graph -> Text
toGraphViz graph@MkGraph{adjacencyMatrix} =
    do
        "graph {\n"
        <> Text.intercalate "\n" [Text.pack ("v" <> show i) | i <- vertices graph]
        <> "\n"
        <> Text.intercalate "\n" [Text.pack ("v" <> show i <> " -- " <> "v" <> show j) | i <- vertices graph, j <- [0 .. i], adjacencyMatrix ! i ! j]
        <> "\n}"

writePNGToFile :: Graph -> FilePath -> IO ()
writePNGToFile graph filePath = do
    _ <- Process.readCreateProcess (Process.proc "dot" ["-Tpng", "-o", filePath]) (Text.unpack (toGraphViz graph))
    pure ()
