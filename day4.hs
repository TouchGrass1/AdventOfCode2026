import Data.List (foldl', sort, dropWhile, nub)
import Data.Ord (Down(..))
inputPath = "input/day4input.txt"

colours = ['r', 'o', 'y', 'g', 'b', 'v']

main :: IO()
main = do
        inp <- lines <$> readFile inputPath
        print inp

options :: String -> String --Finds the known colours
options = dropWhile (== '?') . sort

createBarcode :: String -> String --Ouputs a complete barcode
createBarcode cs
    | length ops == 0 = takeCycle "r"
    | length ops == 1 = takeCycle ops
    where
        ops = nub $ options cs
        takeCycle str = take (length cs) $ cycle str

tryOps :: String -> String -> Bool -- replaces the ? with a char from the option and sees if it's cycle matches
tryOps inp guess = and (map match (zip inp guess))
    where
        match :: (Char, Char) -> Bool
        match (c, c')
            | c == '?' = True
            | otherwise = c == c'
