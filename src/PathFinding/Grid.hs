-- |
-- Paths on a 2D grid of free and blocked cells.
--
-- Positions are @(x, y)@: @x@ is the column, @y@ the row, both from 0 at the
-- top left.
--
-- >>> let g = fromRows (/= '#') ["..#", "..#", "..."]
-- >>> findPath4 g (0, 0) (2, 2)
-- Just [(0,0),(0,1),(0,2),(1,2),(2,2)]
module PathFinding.Grid
  ( Grid
  , Pos
  , fromRows
  , width
  , height
  , isFree
  , neighbors4
  , neighbors8
  , findPath4
  , findPath8
  ) where

import Data.Array.Unboxed (UArray, bounds, inRange, listArray, (!))
import PathFinding (astar, bfs)

-- | A cell's position, @(x, y)@.
type Pos = (Int, Int)

-- | A rectangular grid; each cell is free or blocked.
newtype Grid = Grid (UArray Pos Bool)

instance Show Grid where
  show g = unlines [[if isFree g (x, y) then '.' else '#' | x <- [0 .. width g - 1]] | y <- [0 .. height g - 1]]

-- | Builds a grid from its rows, top row first. The predicate says which
-- cells are free. Short rows are padded with blocked cells.
fromRows :: (cell -> Bool) -> [[cell]] -> Grid
fromRows free rows = Grid (listArray ((0, 0), (h - 1, w - 1)) cells)
  where
    h = length rows
    w = if null rows then 0 else maximum (map length rows)
    cells = concatMap (\r -> take w (map free r ++ repeat False)) rows

-- | Number of columns.
width :: Grid -> Int
width (Grid a) = let ((_, x0), (_, x1)) = bounds a in x1 - x0 + 1

-- | Number of rows.
height :: Grid -> Int
height (Grid a) = let ((y0, _), (y1, _)) = bounds a in y1 - y0 + 1

-- | Whether a position is inside the grid and free.
isFree :: Grid -> Pos -> Bool
isFree (Grid a) (x, y) = inRange (bounds a) (y, x) && a ! (y, x)

-- | The free cells up, down, left and right of a position.
neighbors4 :: Grid -> Pos -> [Pos]
neighbors4 g (x, y) = filter (isFree g) [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]

-- | The free cells around a position, diagonals included. A diagonal move is
-- allowed only when both cells it passes between are free, so a path never
-- cuts a corner.
neighbors8 :: Grid -> Pos -> [Pos]
neighbors8 g p@(x, y) = neighbors4 g p ++ filter diagonalOk diagonals
  where
    diagonals = [(x + dx, y + dy) | dx <- [-1, 1], dy <- [-1, 1]]
    diagonalOk d@(dx, dy) = isFree g d && isFree g (dx, y) && isFree g (x, dy)

-- | The shortest path with 4-way moves, or 'Nothing' when there is none or
-- an end is blocked.
findPath4 :: Grid -> Pos -> Pos -> Maybe [Pos]
findPath4 g from to
  | isFree g from && isFree g to = bfs (neighbors4 g) from to
  | otherwise = Nothing

-- | The shortest path with 8-way moves, where a straight step costs 1 and a
-- diagonal step costs @sqrt 2@. Returns the length and the path, or
-- 'Nothing' when there is none or an end is blocked.
findPath8 :: Grid -> Pos -> Pos -> Maybe (Double, [Pos])
findPath8 g from to
  | isFree g from && isFree g to = astar next octile from to
  | otherwise = Nothing
  where
    next p@(x, y) = [(q, if fst q == x || snd q == y then 1 else sqrt 2) | q <- neighbors8 g p]
    octile (x, y) =
      let dx = fromIntegral (abs (x - fst to))
          dy = fromIntegral (abs (y - snd to))
       in max dx dy + (sqrt 2 - 1) * min dx dy
