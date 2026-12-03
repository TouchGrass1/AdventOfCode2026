import System.IO
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.List as List
import Data.Array as Array

type Tree = Char
type Forrest = [[Tree]]

inputFile = "input/day3input.txt"

main :: IO()
main = do
        inp <- readFile inputFile
        print (count $ toArray $ distances $ lines inp)


-- distances: maps over each row, counting the distance to the next tree from the current tree, if it is a '.' or no more trees, d = 0
distances :: Forrest -> [[Set Int]]
distances forrest = map go forrest
    where
        go :: [Tree] -> [Set Int]
        go [] = []
        go ('#':ts) = gap ts 0 : go ts
        go ('.':ts) = Set.empty : go ts

gap :: [Tree] -> Int -> Set Int
gap [] acc        = Set.empty
gap ('#': ts) acc = Set.insert (acc + 1) (gap ts (acc + 1))
gap ('.': ts) acc = gap ts (acc + 1)

-- for j in forrest.indices:
--  for i in row.indices:
--      for d in row[i]:
--          if d `member` forrest[j+d][i] then sum += 1
--          else pass

-- [[Set Int]]
-- [[Set (1), empty] = 1
--  [Set (1), empty]] = 0
-- --> [1, 0]

toArray :: [[a]] -> Array (Int, Int) a
toArray vss
  = array ((1,1), (w,h))
    [ ((x,y), v)
    | (y, vs) <- zip [1..] vss
    , (x, v) <- zip [1..] vs
    ]
  where
    w = case vss of
      [] -> 0
      vs:_ -> length vs
    h = length vss

count :: Array (Int, Int) (Set Int) -> Int
count dists = length
    [ 1
    | ((i, j), ds) <- Array.assocs dists   -- loop i and j
    , d <- Set.toList ds                   -- loop thriugh sets
    , j + d <= h                           -- checks bounds
    , d `Set.member` (dists ! (i, j + d))  -- checks if d[i][j+d] contains d
    ]
    where
    (_, (_, h)) = Array.bounds dists

----------------------------
-- part 2
