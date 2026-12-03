import System.IO
import qualified Data.Set as Set


type Tree = Char
-- type Row = [Tree]
type Forrest = [[Tree]]

inputFile = "input/day3input.txt"

main :: IO()
main = do
        inp <- readFile inputFile
        print (distances (lines inp))


-- need to create a new recursive call each time I find a a square for each hash only looking down right, to avoid dupes

-- countGrids :: Forrest -> Int
-- countGrids rs = foldl' (\r acc -> acc + go r) 0 rs
--     where
--     go :: [Tree] -> Int
--     go (t:ts) =
--         case t of
--             '.' -> go ts
--             '#' -> squares + go ts

-- squares :: Forrest -> [Tree] -> Int
-- -- counts the number of trees in the tree_i's row and the relative distance (d), then check the dth row and check if it has a tree in pos i and tree in i + d
-- -- i = length of next row - length of current row (can do this since don't need the last row)
-- --
-- squares forrest ts =

-- distances: maps over each row, counting the distance to the next tree from the current tree, if it is a '.' or no more trees, d = 0
distances :: Forrest -> [[[Int]]]
distances forrest = map go forrest
    where
        go :: [Tree] -> [[Int]]
        -- go ts = foldr gap [[]] ts
        go [] = []
        go ('#':ts) = gap ts 0 : go ts
        go ('.':ts) = [] : go ts

gap :: [Tree] -> Int -> [Int]
gap [] acc = []
gap ('#': ts) acc  =  (acc + 1) : gap ts (acc + 1)
gap ('.': ts) acc = gap ts (acc + 1)

-- pairs :: [[[Int]]] -> Int --checks if the ith element of the row j+d is contains d
-- pairs dists = map go dists
--     where
--
---------
-- checks if the ith element of two rows are the same
-- match :: [Int] -> [[Int]] -> [Bool]
-- match (t:ts) (t':ts')
--     |
-- t == t' : match ts ts'
