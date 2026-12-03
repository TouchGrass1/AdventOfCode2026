import Data.Array (Array, assocs, bounds, listArray, (!), array)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.Set (Set)
import qualified Data.Set as Set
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
    | ((r, c), ds) <- assocs grid          -- loop rows and collumns
    , d <- IntSet.toList ds                -- loop thriugh sets
    , r + d <= h                           -- checks bounds
    , d `IntSet.member` (grid ! (r + d, c))  -- checks if d[r+d][c] contains d
    ]
    where
    (_, (h, _)) = bounds grid

----------------------------
-- part 2

type Square = Array (Int, Int) Char

createEmptySquares :: Int -> [Square] -- ccreate grids from [2..l] x [2..l]
createEmptySquares l = map go [2..l]
    where
        go :: Int -> Square
        go n = array ((1,1), (n,n)) [((r,c), if (r == 1 || r == n) && (c == 1 || c == n) then '#' else '.')
                                        | r <- [1..n], c <- [1..n] ]


-- what if I just rotated the grid and then applied the previous
 -- rotateSquares :: Forest -> Forest -- rotas the square one posistion acw
 -- -- rotation logic, acw, get a single list for each ring then run cycle and keep shifing through
 -- rotateSquares sqs = sqs
 --    where
 --        w = length ( head sqs)
 --        h = length sqs

getRings :: Forest -> String -- start is the 1,1 end of the list is 2,1
-- need to get the head and the last of the Forrest and then head and last of the remainder of forest
-- order: head forest, cons on all the head, then the last of forest, then the last of all the middle rows
getRings [] = []
getRings [r] = r
getRings (r:rings) = heads (inside rings) ++ r ++ lasts (inside rings) ++ reverse (last rings)

heads :: Forest -> String
heads = map head

lasts :: Forest -> String
lasts frst = reverse (map head ( map reverse frst))

inside :: [String] -> [String]
inside strs = tail ( reverse strs)




-- split the map into n x n grids and apply check for the intersection, if true add 1, else next square rotation,


-- # . # #    . # # .
-- . . . . -> # . # . -> number of rotations vs n: 2x2 = 0, 3x3 = 1, 4x4 = 2, 5x5 = 3 .. nxn = n - 2
-- # . # .    . . . #
-- # . . #    # # . .
--
--
-- w x y z
-- a b c d --> l a w x y z d o i h g f | m b c n
-- l m n o
-- f g h i
