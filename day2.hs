import System.IO
import Control.Monad
import qualified Data.Map as Map
import qualified Data.Map.Strict as Map.Strict
import Data.Map(Map)
import qualified Data.List as List
import Data.List(List)
import Data.Maybe as Maybe
import Data.Maybe(Maybe)

waypoints = ['r', 'o', 'y', 'g', 'b', 'v']
wayptsMap = Map.fromList [('r', 1), ('o', 2), ('y', 3), ('g', 4), ('b', 5), ('v', 6)]
-- if the next number is greater you add the difference to the distance
-- if the next number is <= then you 6 - abs difference
inputPath = "input/day2input.txt"

toInt :: [Char] -> [Int]
toInt cs = map (\c -> Maybe.fromJust(Map.lookup c wayptsMap)) cs

count :: [Int] -> Int
count (c:c':cs) = dist c c' + count (c':cs) -- [rb]
count _ = 0

dist :: Int -> Int -> Int
dist x y
    | x < y = y - x
    | otherwise = 6 + y - x



main :: IO()
main = do
        inp <- readFile inputPath
        -- let inp = "rbv\n"
        print (count (toInt ('r':head (lines inp))))
