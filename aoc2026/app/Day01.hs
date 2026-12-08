module Main (main) where

import Data.List (sort, reverse)

type Input  = [Int]

parseInput :: String -> [Int]
parseInput = map read . lines


countSorted :: [Int] -> [(Int, Int)]
countSorted [] = []
countSorted [x] = [(1, x)]
countSorted (x:xs) = (1 + length (takeWhile (\y -> y==x) xs) , x) : (countSorted (dropWhile (\y -> y==x) xs))

counter :: [Int] -> [(Int, Int)]
counter lst = let sortLst = sort lst in reverse $ sort $ countSorted sortLst

-- This function is equivalent to the built-in function `product`
mult :: [Int] -> Int
mult factors = foldl (\elem acc -> elem*acc) 1 factors


part1 :: [Int] -> Int
part1 lst = product factors
  where factors = map snd $ take 3 $ counter lst

part2 :: [Int] -> Int
part2 lst = product factors
  where factors = map snd $ take 3 $ reverse $ counter lst


main :: IO ()
main = do
  raw <- readFile "inputs/day01.txt"
  let input = parseInput raw
  putStrLn $ show (part1 input)
  putStrLn $ show (part2 input)
