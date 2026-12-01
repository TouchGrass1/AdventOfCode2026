import System.IO
import Control.Monad
import qualified Data.Map as Map
import qualified Data.Map.Strict as Map.Strict
import Data.Map(Map)
import qualified Data.List as List
import Data.List(List)

inputFile = "input/day1input.txt"

-- main :: IO()
-- main = do
--         inp <- readFile inputFile
--         print (productOf3 $ sortByValueDesc $ countId (lines inp))

countId :: Ord a => [a] -> Map.Map a Int -- creates a map and counts the occurence of all the IDs
countId [] = Map.empty
countId (i:is) = Map.Strict.insertWith (+) i 1 (countId is)

sortByValueDesc m = List.sortBy (\(k1, v1) (k2, v2) -> v2 `compare` v1) $ Map.toList m -- sorts by value

productOf3 :: [(String,Int)] -> Int
productOf3 lst = product $ map (read . fst) (take 3 lst) -- multiplies the 3 most frequent IDs

-- Answer: 59343240

----------------------------------------------------------
-- Part 2
inputFile2 = "input/day1inputPT2.txt"

main :: IO()
main = do
        inp <- readFile inputFile
        print (productOf3 $ sortByValueAsc $ countId (lines inp))

sortByValueAsc m = List.sortBy (\(k1, v1) (k2, v2) -> v1 `compare` v2) $ Map.toList m -- sorts by value

-- Answer: 305154080
