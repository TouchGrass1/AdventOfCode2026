import Data.Array (Array, assocs, bounds, listArray, (!))
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (tails)

type Tree = Char
type Forest = [[Tree]]
type DistGrid = Array (Int, Int) IntSet

inputFile = "input/day3input.txt"

main :: IO()
main = do
        inp <- readFile inputFile
        print $ solve $ lines inp
        where
            solve :: Forest -> Int
            solve = count . toGrid . distances

-- distances: maps over each row, counting the distance to the next tree from the current tree, if it is a '.' or no more trees, d = 0
distances :: Forest -> [[IntSet]]
distances = map rowDists
    where
        rowDists :: [Tree] -> [IntSet]
        rowDists row =
              [ case t of
                  '#' -> IntSet.fromList [d | (d, '#') <- zip [1..] rest] -- creates a list of pairs eg rest = ".#": zip [1..] ".#" --> [(1, '.'), (2, '#')], then only extracts the d that matches to a '#'
                  _   -> IntSet.empty
              | (t : rest) <- tails row -- tails "#.#" == ["#.#", ".#", "#", ""]
              ]

-- for j in Forest.indices:
--  for i in row.indices:
--      for d in row[i]:
--          if d `member` Forest[j+d][i] then sum += 1
--          else pass

-- [[IntSet]]
-- [[Set (1), empty] = 1
--  [Set (1), empty]] = 0
-- --> [1, 0]

toGrid :: [[a]] -> Array (Int, Int) a
toGrid [] = listArray ((1, 1), (0, 0)) []
toGrid rows@(firstRow : _) = listArray ((1, 1), (h, w)) (concat rows)
  where
    h = length rows
    w = length firstRow

count :: DistGrid -> Int
count grid = length
    [ 1
    | ((r, c), ds) <- assocs grid          -- loop i and j
    , d <- IntSet.toList ds                -- loop thriugh sets
    , r + d <= h                           -- checks bounds
    , d `IntSet.member` (grid ! (r + d, c))  -- checks if d[i][j+d] contains d
    ]
    where
    (_, (h, _)) = bounds grid

----------------------------
-- part 2
