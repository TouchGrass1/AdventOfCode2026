import System.IO
import Control.Monad
import qualified Data.List as List
import Data.List (foldl', sortOn)
import Data.Ord (Down(..))

inputPath = "input/day2input.txt"

-- Pattern matching is faster than using a map
toInt :: Char -> Int
toInt 'o' = 1
toInt 'y' = 2
toInt 'g' = 3
toInt 'b' = 4
toInt 'v' = 5
toInt 'r' = 6

-- if the next number is greater you add the difference to the distance
-- if the next number is <= then you 6 - abs difference

count :: [Int] -> Int
count (c:c':cs) = dist c c' + count (c':cs)
    where
        dist x y = (y - x - 1) `mod` 6 + 1
count _ = 0

main :: IO()
main = do
        inp <- takeWhile (/= '\n') <$> readFile inputPath
        let nums = sortOn Down . map toInt $ ('r':inp)
        print (count' nums)

-- Optimizations
-- reverse $ sort is slower than sortOn Down (down just reverses the comparison so 2 < 5 = True but Down (2<5) = Falsee, hence in desc order)
-- because reverse and sort requires two passes while sortOn Down requires one

-- part 2 answer = 5749

-- Making count tail-recursive
count' :: [Int] -> Int
count' [] = 0
count' (x:xs) = fst $ foldl' step (0, x) xs -- (0, x) the 0 is the acc and the x is the starting position, using fold
-- a foldl' is used over a foldr since foldr' are better at reducing a list into a single vale eg a sum or a count
-- while a foldr is better used for building new structures like a list or a (++) and early exits
    where
        step (!acc, prev) curr = (acc + dist prev curr, curr) -- the reason the pair is used is so can have access to two values at once, otherwise would only have access to the head
        -- the !acc forces haskell to calculate the distance after each pass to avoid the thunk
        dist x y = (y - x - 1) `mod` 6 + 1
