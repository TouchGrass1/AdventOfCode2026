import Data.Char (digitToInt, intToDigit)
import Data.List (nubBy, foldl', sortOn)
import Data.Set (Set)
import qualified Data.Set as Set

-- for revision try and re-implement toOctal!
inputPath = "input/day5input.txt"

main :: IO()
main = do
        inp <-  words . takeWhile (/= '\n') <$> readFile inputPath
        print (sortOn fst (applyFuns inp))
        print (sum (map (read . fst) (applyFuns inp)))


applyFuns :: [String] -> [(String, [String])]
applyFuns ops = nubBy (\x y -> fst x == fst y) (Set.toList (applyFuns' ops (Set.fromList [("0", [])])))
    where
        applyFuns' :: [String] -> Set (String, [String]) -> Set (String, [String])
        applyFuns' [] acc = acc
        applyFuns' ops pairs
            | res `Set.isSubsetOf` pairs = pairs
            | otherwise = applyFuns' ops (Set.union pairs res)
            where res = Set.fromList [(fillEmpty $ dropLeading $ functions op curr, op:history) |
                                        op <- ops,
                                        (curr,history) <- Set.toList pairs,
                                        length history < 3]

functions :: String -> String -> String
functions "[bksp]" inp = init inp
functions "[oct]" inp = map intToDigit (toOctal (read inp))
functions ['[', a, '-', '>', b, ']'] inp = myReplace a b inp
functions ['[', '*', a, ']' ] inp = show (read inp * digitToInt a)
functions ['[', '/', a, ']' ] inp = show (read inp `div` digitToInt a)
functions ['[', a, ']'] inp = inp ++ [a]


fillEmpty :: String -> String -- replaces the empty string with "0"
fillEmpty "" = "0"
fillEmpty cs = cs

dropLeading :: String -> String -- drops leading 0s
dropLeading "0" = "0"
dropLeading cs = dropWhile (== '0') cs

myReplace :: Char -> Char -> String -> String
myReplace _ _ "" = ""
myReplace a b (c:cs)
    | c == a = b : myReplace a b cs
    | otherwise = c : myReplace a b cs

toOctal :: Int -> [Int]
toOctal 0 = [0]
toOctal n = go n []
    where
        go 0 acc = acc
        go k acc = let (q, r) = k `divMod` 8
                    in go q (r : acc)
