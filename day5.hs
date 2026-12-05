import Data.Char (digitToInt, intToDigit)
import Data.List (nubBy, foldl', sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)

-- for revision try and re-implement toOctal!
-- and use the list comprehension methods eg Let
-- and to apply a list of functions to a list of values
inputPath = "input/day5input.txt"

main :: IO()
main = do
        inp <-  words . takeWhile (/= '\n') <$> readFile inputPath
        let results = applyFuns inp
        -- print (sortOn fst (applyFuns inp))
        print $ sum (map (read . fst) results)


applyFuns :: [String] -> [(String, [String])]
applyFuns ops = Map.toList $ applyFuns' (Map.singleton "0" [])
    where
        normalize = fillEmpty . dropLeading

        applyFuns' :: Map String [String] -> Map String [String]
        applyFuns' seen
            | Map.null res = seen
            | otherwise = applyFuns' (Map.union seen res)
            where res = Map.fromList [(res, op:history) |
                                        op <- ops,
                                        (curr,history) <- Map.toList seen,
                                        let res = normalize (functions op curr),
                                        res `Map.notMember` seen,
                                        length res <= 4]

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
myReplace a b cs = map (\c -> if c == a then b else c) cs

toOctal :: Int -> [Int]
toOctal 0 = [0]
toOctal n = go n []
    where
        go 0 acc = acc
        go k acc = let (q, r) = k `divMod` 8
                    in go q (r : acc)
