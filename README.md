# pathfinding

Shortest paths in Haskell: breadth first search, Dijkstra and A*, over any graph you can describe with a neighbour function, with helpers for 2D grids and weighted graphs.

```haskell
import PathFinding
import PathFinding.Grid
import PathFinding.Graph

-- any graph: a neighbour function, each step with its cost
dijkstra (\n -> [(n + 1, 1), (n * 2, 1)]) 1 (10 :: Int)
-- Just (4,[1,2,4,5,10])

-- a grid: '#' is a wall, positions are (x, y) from the top left
let maze = fromRows (/= '#') ["..#", "..#", "..."]
findPath4 maze (0, 0) (2, 2)
-- Just [(0,0),(0,1),(0,2),(1,2),(2,2)]
findPath8 maze (0, 0) (2, 2)   -- diagonals cost sqrt 2, never cut a corner
-- Just (3.414213562373095,[(0,0),(1,1),(1,2),(2,2)])

-- a weighted graph from its edges
shortestPath (fromEdges [("a", "b", 4), ("a", "c", 1), ("c", "b", 2)]) "a" "b"
-- Just (3,["a","c","b"])
```

Every search returns the path from the start to the goal, both included, or `Nothing` when the goal cannot be reached. Costs must not be negative. `astar` takes a heuristic too: the result is the cheapest path when it never overestimates the remaining cost.

## Build and test

```sh
cabal build
cabal test
```

The test suite checks every search against a brute force reference on thousands of random grids and graphs.

## License

MIT
