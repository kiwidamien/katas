
{-# OPTIONS_GHC -fdefer-typed-holes #-}

module Main (main) where

import qualified Data.Set as Set
import Data.Foldable (foldl')

data Operation = AddDigit Int | Multiply Int | Divide Int | Replace Char Char | Oct | BkSpace deriving (Show, Eq)

process :: Int -> Operation -> Int
process start (AddDigit x) = start*10 + x
process start (Multiply x) = start*x
process start (Divide x) = div start x
process start BkSpace = div start 10
process start Oct = decToOct start
process start (Replace aChar bChar) = read $ [if c == aChar then bChar else c | c <- show start] 

parseInstruction :: String -> Operation
parseInstruction "[oct]" = Oct
parseInstruction "[bksp]" = BkSpace
parseInstruction ('[':xs) = go (takeWhile (/=']') xs)
    where go :: String -> Operation
          go ('*':xs) = Multiply (read xs)
          go ('/':xs) = Divide (read xs)
          go [x, '-', '>', y] = Replace (x) (y)
          go xs = AddDigit (read xs)


parseInstructionSet :: String -> [Operation]
parseInstructionSet s = map parseInstruction $ words s


example = "[9] [*9] [/2] [1->9] [oct] [bksp]"

-- Converts a decimal number into the DIGITS it would have in Oct form
-- but then takes that number as a decimal number
-- e.g. 64 in decimal is 100 in Oct, but then we re-interpret 100 in Decimal
-- so decToOct 64 = 100
decToOct :: Int -> Int
decToOct 0 = 0
decToOct x = let digit = (mod x 8) in digit + 10 * (decToOct (div x  8))


ps :: Int -> [a] -> [[a]]
ps 0 _ = [[]]
ps _ [] = [[]]
ps n ops = [op:rest | op <- ops, rest <- ps (n-1) ops]


psAndUnder :: Int -> [a] -> [[a]]
psAndUnder n ops = concat $ [ps n' ops| n' <- [0..n]]


press :: [Operation] -> Int
press ops = foldl' (\result op -> process result op) 0 ops


options :: [Operation] -> Int -> [Int]
options ops n = Set.toList $ Set.fromList $ map press sequences
  where sequences = psAndUnder n ops


dfs :: [Operation] -> Set.Set Int
dfs ops = go (Set.fromList [0]) [0] ops
  where process' :: Int -> Operation -> Int
        process' start op = let p = process start op in if p > 9999 then start else p
        go :: (Set.Set Int) -> [Int] -> [Operation] -> Set.Set Int
        go acc [] _ = acc
        go acc (x:xs) ops = let 
            newCandidates = Set.fromList [process' x o | o <- ops]
            filteredCandidates = Set.toList $ Set.difference newCandidates acc
            newAcc = Set.insert x acc
            in go newAcc (filteredCandidates ++ xs) ops


part1 :: String -> Int
part1 raw = sum $ options (parseInstructionSet raw) 3

part2 :: String -> Int
part2 raw = sum $ dfs $ parseInstructionSet raw


main :: IO ()
main = do
    raw <- readFile "inputs/day05.txt"
    let part1Answer = part1 raw
    let part2Answer = part2 raw
    print part1Answer
    print part2Answer