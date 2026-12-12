-- |
-- Shortest paths over any graph you can describe with a neighbour function.
--
-- Each search takes the start and the goal, and returns the path from the
-- start to the goal (both included), or 'Nothing' when the goal cannot be
-- reached.
--
-- >>> let next n = [(n + 1, 1), (n * 2, 1)] :: [(Int, Int)]
-- >>> dijkstra next 1 10
-- Just (4,[1,2,4,5,10])
--
-- Grids and weighted graphs have ready made helpers in "PathFinding.Grid"
-- and "PathFinding.Graph".
module PathFinding
  ( bfs
  , dijkstra
  , astar
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- | Breadth first search: the path with the fewest steps, when every step
-- costs the same.
--
-- >>> bfs (\n -> [n + 1, n * 2]) 1 (10 :: Int)
-- Just [1,2,4,5,10]
bfs :: Ord node => (node -> [node]) -> node -> node -> Maybe [node]
bfs next start goal
  | start == goal = Just [start]
  | otherwise = go [start] [] (Map.singleton start start)
  where
    go [] [] _ = Nothing
    go [] later parents = go (reverse later) [] parents
    go (n : ns) later parents =
      let fresh = filter (`Map.notMember` parents) (dedupe (next n))
          parents' = foldr (\m -> Map.insert m n) parents fresh
       in if goal `elem` fresh
            then Just (reverse (walkBack parents' goal))
            else go ns (reverse fresh ++ later) parents'
    walkBack parents n
      | n == start = [start]
      | otherwise = n : walkBack parents (parents Map.! n)
    dedupe = Set.toList . Set.fromList

-- | Dijkstra's algorithm: the cheapest path when steps have costs.
-- The neighbour function gives each neighbour with the cost of the step to
-- it. Costs must not be negative. Returns the total cost and the path.
dijkstra ::
  (Ord node, Ord cost, Num cost) =>
  (node -> [(node, cost)]) ->
  node ->
  node ->
  Maybe (cost, [node])
dijkstra next = astar next (const 0)

-- | A* search: 'dijkstra' guided by a heuristic, the estimated cost from a
-- node to the goal. The result is the cheapest path when the heuristic never
-- overestimates the real remaining cost (for instance the Manhattan distance
-- on a 4-way grid). Costs must not be negative.
astar ::
  (Ord node, Ord cost, Num cost) =>
  -- | neighbours of a node, each with the cost of the step to it
  (node -> [(node, cost)]) ->
  -- | estimated cost from a node to the goal
  (node -> cost) ->
  node ->
  node ->
  Maybe (cost, [node])
astar next estimate start goal =
  go (Set.singleton (estimate start, start)) (Map.singleton start 0) Map.empty
  where
    go open best parents = case Set.minView open of
      Nothing -> Nothing
      Just ((_, n), open')
        | n == goal -> Just (best Map.! n, reverse (walkBack parents n))
        | otherwise ->
            let g = best Map.! n
                (open'', best', parents') = foldl (relax n g) (open', best, parents) (next n)
             in go open'' best' parents'

    relax from g (open, best, parents) (to, step)
      | maybe True (> g') old =
          ( Set.insert (g' + estimate to, to) (dropOld open)
          , Map.insert to g' best
          , Map.insert to from parents
          )
      | otherwise = (open, best, parents)
      where
        g' = g + step
        old = Map.lookup to best
        dropOld = maybe id (\o -> Set.delete (o + estimate to, to)) old

    walkBack parents n = case Map.lookup n parents of
      Nothing -> [n]
      Just p -> n : walkBack parents p
