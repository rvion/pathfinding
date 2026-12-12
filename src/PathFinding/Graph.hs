-- |
-- Shortest paths in a weighted graph given as a list of edges.
--
-- >>> let g = fromEdges [("a", "b", 4), ("a", "c", 1), ("c", "b", 2)] :: Graph String Int
-- >>> shortestPath g "a" "b"
-- Just (3,["a","c","b"])
module PathFinding.Graph
  ( Graph
  , fromEdges
  , fromUndirectedEdges
  , neighbors
  , shortestPath
  ) where

import qualified Data.Map.Strict as Map
import PathFinding (dijkstra)

-- | A directed graph whose edges carry a cost.
newtype Graph node cost = Graph (Map.Map node [(node, cost)])
  deriving (Eq, Show)

-- | Builds a directed graph from @(from, to, cost)@ edges.
fromEdges :: Ord node => [(node, node, cost)] -> Graph node cost
fromEdges es = Graph (Map.fromListWith (flip (++)) [(a, [(b, c)]) | (a, b, c) <- es])

-- | Builds a graph where each edge goes both ways.
fromUndirectedEdges :: Ord node => [(node, node, cost)] -> Graph node cost
fromUndirectedEdges es = fromEdges (es ++ [(b, a, c) | (a, b, c) <- es])

-- | The nodes an edge leads to from a node, each with the edge's cost.
neighbors :: Ord node => Graph node cost -> node -> [(node, cost)]
neighbors (Graph m) n = Map.findWithDefault [] n m

-- | The cheapest path and its cost, or 'Nothing' when the goal cannot be
-- reached. Costs must not be negative.
shortestPath :: (Ord node, Ord cost, Num cost) => Graph node cost -> node -> node -> Maybe (cost, [node])
shortestPath g = dijkstra (neighbors g)
