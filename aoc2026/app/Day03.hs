module Main (main) where

import Data.List (sort, reverse, groupBy)
import Data.List.Split (wordsBy)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Vector.Unboxed (MVector(MV_2), find)

type Row = Int
type Column = Int 
type ColMap = Map.Map Column (Set.Set Row)
type RowMap = Map.Map Row (Set.Set Column)


swap :: (a,b) -> (b, a)
swap (a,b) = (b,a)

getExample :: IO ([[String]])
getExample = wordsBy null . lines <$> readFile "inputs/day03_example.txt"

getExampleN :: Int -> IO ([String])
getExampleN num = head . drop (num) . wordsBy null . lines <$> readFile "inputs/day03_example.txt"


findHashLocations :: [String] -> [(Row, Column)]
findHashLocations grid = [(row, col) | (row, line) <- zip [0..] grid, (col, char) <- zip [0..] line, char=='#']


makeRowMap :: [(Row, Column)] -> RowMap
makeRowMap hash_locations = Map.fromList preMap
  where preMap = map (\lst -> (fst $ head lst, Set.fromList $ map snd lst)) $ groupBy (\x y -> (fst x)==(fst y)) hash_locations


makeColMap :: [(Row, Column)] -> ColMap
makeColMap hash_locations = makeRowMap $ sort $ map swap hash_locations


isUpperLeftCornerFromHowManySquares :: (Row, Column) -> ColMap -> RowMap -> Int
isUpperLeftCornerFromHowManySquares (row, col) colMap rowMap = sum hasLowerRight
  where candidateDistances = [c - col | c <- Set.toList $ Map.findWithDefault Set.empty row rowMap, c > col]
        neededLowerRight = [(row + dist, col + dist) | dist <- candidateDistances, elem (row + dist) (Map.findWithDefault Set.empty col colMap)]
        hasLowerRight = [1 | (r', c') <- neededLowerRight, elem c' (Map.findWithDefault Set.empty r' rowMap)]


candidateUpperRight :: (Ord a, Ord b) => [(a, b)] -> (a, b) -> [(a, b)]
candidateUpperRight hash_locations (row, col) = [(r', c') | (r', c') <- hash_locations, c' > col]


howManyUpperLeftCornerNonAlignedSquares :: (Row, Column) -> ColMap -> RowMap -> Int 
howManyUpperLeftCornerNonAlignedSquares (row, col) colMap rowMap = 0
  where candidateVectors = 0

generateCoords:: (Row, Column) -> (Row, Column) -> Set.Set (Row, Column)
generateCoords (upperLeftRow, upperLeftCol) (upperRightRow, upperRightCol) = Set.fromList [
  (upperLeftRow, upperLeftCol), (upperRightRow, upperRightCol),
  (upperLeftRow + vX, upperLeftCol - vY),
  (upperRightRow + vX, upperRightCol - vY)
  ]
  where (vX, vY) = (upperRightCol - upperLeftCol, upperRightRow - upperLeftRow)


countSquares :: [(Row, Column)] -> Int
countSquares hash_locations = sum [isUpperLeftCornerFromHowManySquares loc colMap rowMap | loc <- hash_locations]
  where colMap = makeColMap hash_locations
        rowMap = makeRowMap hash_locations


generateSquares :: [(Row, Column)] -> [Set.Set (Row, Column)]
generateSquares hash_locations = [c | c <- candidate_coords, Set.isSubsetOf c hash_set]
  where colMap = makeColMap hash_locations
        rowMap = makeRowMap hash_locations
        hash_set = Set.fromList hash_locations
        candidate_upper_coords =  concat $ [map (\ur -> (loc, ur)) $ candidateUpperRight hash_locations loc | loc <- hash_locations]
        candidate_coords = map (\(left,right) -> generateCoords left right) candidate_upper_coords

        
countSquaresRotated :: [(Row, Column)] -> Int
countSquaresRotated hash_locations = length $ Set.toList $ Set.fromList $ sort $ generateSquares hash_locations 


part1 :: [String] -> Int
part1 stringGrid = countSquares $ findHashLocations stringGrid


part2 :: [String] -> Int
part2 stringGrid = countSquaresRotated $ findHashLocations stringGrid

main :: IO ()
main = do
  raw <- lines <$> readFile "inputs/day03.txt"
  let value = part1 raw
  let value2 = part2 raw
  print value
  print value2