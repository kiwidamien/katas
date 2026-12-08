module Main (main) where

import qualified Data.Set as Set
import qualified Data.Map as Map
import qualified Data.List as List

import Data.Foldable (foldl')

data Instruction = Location (Int,Int) | Relative String (Int,Int) | Between String String deriving (Show, Eq)

getExample :: IO ([String])
getExample = lines <$> readFile "inputs/day07_example.txt"


toTuple :: String -> (Int, Int)
toTuple s = let (p1, p2) = (takeWhile (/=',') s, drop 1 $ dropWhile (/=',') s) in (read p1, read p2)


--parseLine :: String -> String
parseLine s = go (words s)
  where go (x:"is":"at":y:[]) = let p = toTuple y in (x, Location p)
        go (x:"is":rel:"from":y:[]) = let p = toTuple (filter (/='+') rel) in (x, Relative y p)
        go (x:"is":"between":src1:"and":src2:[]) = (x, Between src1 src2)

iterMap :: (Map.Map String (Int, Int)) -> [(String, Instruction)] -> ((Map.Map String (Int, Int)), [(String, Instruction)])
iterMap m instructions = go m instructions []
  where go::(Map.Map String (Int, Int)) -> [(String, Instruction)] -> [(String, Instruction)] -> ((Map.Map String (Int, Int)), [(String, Instruction)])
        go m [] rem = (m, rem)
        go m ((s, Location loc):xs) rem
          | Map.member s m = go m xs rem
          | otherwise = go (Map.insert s loc m) xs rem
        go m ((s, Relative other (xo, yo)):xs) rem
          | Map.member s m = go m xs rem
          | Map.member other m = let (x',y') = (Map.findWithDefault (0,0) other m) in go (Map.insert s (x'+xo, y'+yo) m) xs rem
          | otherwise = go m xs  ((s, Relative other (xo, yo)):rem)
        go m ((s, Between x y):rst) rem
          | Map.member s m = go m rst rem
          | (Map.member x m) && (Map.member y m) = let 
            (x1, y1) = Map.findWithDefault (0, 0) x m
            (x2, y2) = Map.findWithDefault (0, 0) y m 
            (c1, c2) = (div (x1+x2) 2, div (y1+y2) 2)
            in go (Map.insert s (c1, c2) m ) rst rem
          | otherwise = go m rst ((s, Between x y):rem)

fixedMap :: (Map.Map String (Int, Int)) -> [(String, Instruction)] -> ((Map.Map String (Int, Int)), [(String, Instruction)])
fixedMap m instructions 
    | Map.member "SHOVEL" m = (m, instructions)
    | m' == m = (m', i')
    | otherwise = fixedMap m' i'
    where (m', i') = iterMap m instructions


main :: IO ()
main = do
    print "This is day 7"