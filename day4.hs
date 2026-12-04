import Data.List (nub)
import Data.Ord (Down(..))
import System.IO
inputPath = "input/day4input.txt"

colours = ['r', 'o', 'y', 'g', 'b', 'v']

main :: IO()
main = do
        inp <- lines <$> readFile inputPath
        print (sum (map (\i -> findMin i 1) inp))

-- if they are all the same (eg "rr") then return the option
-- (rbrb) check if all even and odds are equal
-- (rbyrby) check every third char match (starting from 0, 1, 2)
-- then check if every 4th char match (starting from 0, 1, 2, 3) etc

findMin :: String -> Int -> Int
findMin inp n
    | and (check n (n-1) inp) = n
    | otherwise = findMin inp (n+1)

check :: Int -> Int -> String -> [Bool] -- n is to check the nth letter, i is the starting index (start at 1)
check n 0 inp = [checkAllsame n inp]
check n i inp = checkAllsame n (drop i inp) : check n (i-1) inp

checkAllsame :: Int -> String -> Bool
checkAllsame n inp = length (nub (filter (/= '?') (every n inp))) <= 1

every :: Int -> [a] -> [a]
every _ []     = []
every n (x:xs) = x : every n (drop (n - 1) xs)
