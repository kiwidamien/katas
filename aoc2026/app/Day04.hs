module Main (main) where

import qualified Data.Set as Set

data Color = Red | Green | Blue | Violet | Orange | Yellow
    deriving (Show, Eq, Ord, Enum, Bounded)
data Wild = Wild deriving (Show)

getExamples :: IO [String]
getExamples = lines <$> readFile "inputs/day04_example.txt"

charToColor :: Char -> Color
charToColor 'r' = Red
charToColor 'g' = Green
charToColor 'b' = Blue
charToColor 'v' = Violet
charToColor 'o' = Orange
charToColor 'y' = Yellow

-- Note that a '?' can be anything, so "?rb" is actually 
-- one of "rrb", "grb", "brb", "vr"

convert = charToColor

parse :: String -> [[Color]]
parse [] = [[]]
parse ('?':xs) = [ c:rest | c <- [minBound .. maxBound], rest <- parse xs]
parse (c:xs) = [ (convert c):rest | rest <- parse xs]


restrictedParse :: String -> [[Color]]
restrictedParse s = go usedColors s
  where usedColors = Set.toList $ Set.fromList [convert c | c <- s, c /= '?']
        go _ [] = [[]]
        go ([]) xs = [take (length xs) $ repeat c | c <- [minBound .. maxBound]]
        go used ('?':xs) = [ c:rest | c <- used, rest <- go used xs]
        go used (c:xs) = [(convert c):rest | rest <- go used xs]


minInstructions :: Eq a => [a] -> Int
minInstructions [] = 0
minInstructions cSeq = head $ [n | n <- [1..lenSeq], generated <- [take lenSeq $ cycle (take n cSeq)], generated == cSeq]
  where lenSeq = length cSeq


minInstructionOfPossibilities :: Eq a => [[a]] -> Int
minInstructionOfPossibilities cSeqs = minimum $ map minInstructions cSeqs

main :: IO ()
main = do
    raw <- lines <$> readFile "inputs/day04.txt"
    let value = sum $ map  minInstructionOfPossibilities $ (map restrictedParse raw)
    print value