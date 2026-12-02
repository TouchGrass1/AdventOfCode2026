import System.IO
import Control.Monad
import qualified Data.List as List
import Data.List (foldl', sortOn)
import Data.Ord (Down(..))

inputPath = "input/day2input.txt"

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
        print (count nums)

-- Optimizations
-- reverse $ sort is slower than sortOn Down (down just reverses the comparison so 2 < 5 = True but Down (2<5) = Falsee, hence in desc order)
-- because reverse and sort requires two passes while sortOn Down requires one

-- part 2 answer = 5749
