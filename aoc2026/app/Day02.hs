module Main (main) where
import Data.List (sort)
import Data.List (elemIndex, sortBy)
import Data.Ord (comparing)

initialPath :: [Char]
initialPath = cycle "roygbv"


countSorted :: [Char] -> [(Int, Char)]
countSorted [] = []
countSorted [x] = [(1, x)]
countSorted (x:xs) = (1 + length (takeWhile (\y -> y==x) xs) , x) : (countSorted (dropWhile (\y -> y==x) xs))

counter :: [Char] -> [(Int, Char)]
counter lst = let sortLst = sort lst in reverse $ sort $ countSorted sortLst

sortCustom ::  [(Int, Char)] -> [(Int, Char)]
sortCustom = sortBy (\(c1, l1) (c2, l2) -> comparing (`elemIndex` (reverse "oygbvr")) l1 l2)

buildString :: [(Int, Char)] -> [Char]
buildString [] = []
buildString (f:lst) = let (n, c) = f in (take n $ repeat c) ++ (buildString lst)

consume :: [Char] -> Char -> ([Char], Int)
consume [] _ = ([], 0)
consume lst letter = let n = 1 + (length $ takeWhile (\c -> c /= letter) $ (drop 1 lst)) in (drop n lst, n)

part1 :: [Char] -> Int
part1 path = snd $ foldl (\acc letter -> let (path', n) = consume (fst acc) letter in (path', n + (snd acc))) (initialPath, 0) path

part2 :: [Char] -> Int
part2 path =  part1 $ buildString $ sortCustom $ counter path


main :: IO ()
main = do
    raw <- readFile "inputs/day02.txt"
    let value = part1 raw
    let value2 = part2 raw
    print value
    print value2