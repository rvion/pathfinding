# Changelog

## 0.2.0.0

A rewrite. The 0.1 API is gone.

- `PathFinding`: `bfs`, `dijkstra` and `astar` over a neighbour function. Each returns `Maybe` the path from the start to the goal, so an unreachable goal is `Nothing`, not an error.
- `PathFinding.Grid`: an array backed grid, `findPath4` and `findPath8` (diagonal steps cost `sqrt 2` and never cut a corner).
- `PathFinding.Graph`: weighted graphs from a list of edges, `shortestPath`.
- Fixed: 0.1 ran a depth first search, so its paths were not the shortest; its graph instance was a stub that crashed; its LICENSE file was empty.
- The example modules are no longer exposed by the library.
- A QuickCheck suite checks every search against a brute force reference.

## 0.1.0.0

First release (2015).
