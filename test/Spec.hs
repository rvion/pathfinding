module Main (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import PathFinding
import PathFinding.Graph
import PathFinding.Grid
import System.Exit (exitFailure)
import Test.QuickCheck

-- a small random grid, with a start and a goal inside it
data Case = Case [String] Pos Pos deriving (Show)

instance Arbitrary Case where
  arbitrary = do
    w <- chooseInt (1, 8)
    h <- chooseInt (1, 8)
    rows <- vectorOf h (vectorOf w (frequency [(3, pure '.'), (1, pure '#')]))
    a <- (,) <$> chooseInt (0, w - 1) <*> chooseInt (0, h - 1)
    b <- (,) <$> chooseInt (0, w - 1) <*> chooseInt (0, h - 1)
    pure (Case rows a b)

-- reference: Bellman-Ford relaxation until nothing changes, no shared code with the library
reference :: (Ord n, Ord c, Num c) => (n -> [(n, c)]) -> n -> Map.Map n c
reference next start = go (Map.singleton start 0)
  where
    go d =
      let d' = Map.unionWith min d (Map.fromListWith min [(m, c + s) | (n, c) <- Map.toList d, (m, s) <- next n])
       in if d' == d then d else go d'

stepCost :: Pos -> Pos -> Double
stepCost (x, y) (x', y') = if x == x' || y == y' then 1 else sqrt 2

-- a path is valid when it goes from a to b through allowed steps
validPath :: (Pos -> [Pos]) -> Pos -> Pos -> [Pos] -> Bool
validPath next a b p = take 1 p == [a] && take 1 (reverse p) == [b] && and (zipWith (\u v -> v `elem` next u) p (drop 1 p))

prop_grid4 :: Case -> Property
prop_grid4 (Case rows a b) =
  let g = fromRows (== '.') rows
      ref = Map.lookup b (reference (\p -> [(q, 1 :: Int) | q <- neighbors4 g p]) a)
   in case findPath4 g a b of
        Nothing -> counterexample "no path, but the reference reaches it" (not (isFree g a) || ref == Nothing)
        Just p -> validPath (neighbors4 g) a b p .&&. Just (length p - 1) === ref

prop_grid8 :: Case -> Property
prop_grid8 (Case rows a b) =
  let g = fromRows (== '.') rows
      ref = Map.lookup b (reference (\p -> [(q, stepCost p q) | q <- neighbors8 g p]) a)
   in case findPath8 g a b of
        Nothing -> counterexample "no path, but the reference reaches it" (not (isFree g a) || ref == Nothing)
        Just (c, p) ->
          validPath (neighbors8 g) a b p
            .&&. counterexample "cost is not the sum of its steps" (abs (c - sum (zipWith stepCost p (drop 1 p))) < 1e-9)
            .&&. counterexample ("reference " ++ show ref) (maybe False (\r -> abs (c - r) < 1e-9) ref)

-- a small random directed graph with costs from 0 to 9
prop_graph :: Property
prop_graph = forAll edges $ \es -> forAll node $ \a -> forAll node $ \b ->
  let g = fromEdges es
      ref = Map.lookup b (reference (neighbors g) a)
   in case shortestPath g a b of
        Nothing -> ref === Nothing
        Just (c, p) ->
          Just c === ref
            .&&. take 1 p === [a]
            .&&. take 1 (reverse p) === [b]
            .&&. counterexample "cost is not the sum of its edges" (stepsHaveCost g p c)
  where
    node = chooseInt (0, 7)
    edges = listOf ((,,) <$> node <*> node <*> chooseInt (0, 9))
    -- each step takes the cheapest of its parallel edges; minimum fails loud on a step with no edge
    stepsHaveCost g p c = c == sum (zipWith (\u v -> minimum [k | (w, k) <- neighbors g u, w == v]) p (drop 1 p))

-- astar with an admissible heuristic finds what dijkstra finds
prop_astar :: Case -> Property
prop_astar (Case rows a b) =
  let g = fromRows (== '.') rows
      next p = [(q, 1 :: Int) | q <- neighbors4 g p]
      manhattan (x, y) = abs (x - fst b) + abs (y - snd b)
   in isFree g a ==> fmap fst (astar next manhattan a b) === fmap fst (dijkstra next a b)

examples :: Property
examples =
  conjoin
    [ dijkstra (\n -> [(n + 1, 1), (n * 2, 1)]) 1 (10 :: Int) === Just (4 :: Int, [1, 2, 4, 5, 10])
    , bfs (\n -> [n + 1, n * 2]) 1 (10 :: Int) === Just [1, 2, 4, 5, 10]
    , findPath4 (fromRows (/= '#') ["..#", "..#", "..."]) (0, 0) (2, 2) === Just [(0, 0), (0, 1), (0, 2), (1, 2), (2, 2)]
    , shortestPath (fromEdges [("a", "b", 4), ("a", "c", 1), ("c", "b", 2)] :: Graph String Int) "a" "b" === Just (3, ["a", "c", "b"])
    , bfs (const []) 'a' 'a' === Just "a"
    , dijkstra (const []) 'a' 'b' === (Nothing :: Maybe (Int, String))
    , findPath4 (fromRows (/= '#') ["#."]) (0, 0) (1, 0) === Nothing
    ]

main :: IO ()
main = do
  rs <-
    sequence
      [ quickCheckResult (once examples)
      , quickCheckResult (withNumTests 2000 prop_grid4)
      , quickCheckResult (withNumTests 2000 prop_grid8)
      , quickCheckResult (withNumTests 2000 prop_graph)
      , quickCheckResult (withNumTests 2000 prop_astar)
      ]
  unless (all isSuccess rs) exitFailure
