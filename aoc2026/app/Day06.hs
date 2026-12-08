module Main (main) where

import qualified Data.Set as Set
import qualified Data.Map as Map
import qualified Data.List as List

import Data.Foldable (foldl')

type AdjMap = Map.Map Int [Int]


getExample :: IO (AdjMap)
getExample = makeUndirected <$> map parseLine <$> lines <$> readFile "inputs/day06_example.txt"

getReal :: IO (AdjMap)
getReal = makeUndirected <$> map parseLine <$> lines <$> readFile "inputs/day06.txt"


mySplit :: Char -> String -> [String]
mySplit c [] = []
mySplit c s = let start = (takeWhile (/= c) s) in start:(mySplit c $ drop ((length start)+ 1) s)

parseLine :: String -> (Int, [Int])
parseLine s = ((read $ takeWhile (/= '-') s ), [read num | num <- mySplit ',' rst])
  where rst = drop 1 $ dropWhile (/= '-') s


-- Building an adjency list for a graph
-- Already have [(1, [2, 3, 4]), (6, [4,5])]
-- which indicates that 1 is connected to 2, 3, 4; 6 is connected to 4 and 5.
-- Now need the opposite direction
-- getSecondAdj [(1, [2, 3, 4]), (6, [4,5])] returns
-- [(2, [1]), (3, [1]), (4, [1,6]), (5, [6])]
-- Ultimately want to combine these into a Map of Map.Map Int [Int]
_getSecondAdj :: (Ord a, Ord b) => [(b, [a])] -> [(a, [b])]
_getSecondAdj tmp = map (\element -> (fst $ head element, map snd element)) groupedList
    where groupedList = List.groupBy (\element other -> (fst element) == (fst other)) $ List.sort $ concat $ map (\element -> [(s, fst element) | s<-snd element]) tmp


getSecondAdj :: Ord a => [(b, [a])] -> Map.Map a [b]
getSecondAdj edges =
    Map.fromListWith (++)
        [ (destination, [source])
        | (source, destinations) <- edges
        , destination <- destinations
        ]

makeUndirected :: Ord a => [(a, [a])] -> Map.Map a [a]
makeUndirected edges =
    Map.unionWith (++)
        (Map.fromList edges)
        (getSecondAdj edges)


numSites :: AdjMap -> Int 
numSites map = length $ Map.keys map


findCorners :: AdjMap -> [Int]
findCorners m = [k | (k, v) <- Map.toList m, length v==2 ]


findSideLength :: AdjMap -> Int
findSideLength m = head $ take 1 $ [n | n <- [1..(length m)], n*n >= length m]

halfWayDistance :: Int -> Int
halfWayDistance sideLength = sideLength - 1

centerNode :: AdjMap -> Set.Set Int
centerNode m = intersectAll allBFS
  where cnrs = findCorners m
        side = findSideLength m
        halfway = halfWayDistance side
        allBFS = map (\c -> Map.findWithDefault Set.empty halfway (bfs c m)) cnrs


intersectAll :: Ord a => [Set.Set a] -> Set.Set a
intersectAll []     = Set.empty
intersectAll (s:ss) = foldl' Set.intersection s ss


bfs :: Int -> AdjMap -> Map.Map Int (Set.Set Int)
bfs src adj = go (Set.singleton src) [ (src, 0) ] [] Map.empty
    where
        go visited front back result =
            case front of
                [] -> case back of
                    [] -> result
                    _  -> go visited (reverse back) [] result

                (nextSite, currDist):rst ->
                    let neighbors = Map.findWithDefault [] nextSite adj

                        (visited', back') =
                            foldl' enqueue (visited, back) neighbors

                        enqueue (vis, q) n
                            | Set.member n vis = (vis, q)
                            | otherwise =
                                (Set.insert n vis, (n, currDist + 1):q)

                        result' =
                            Map.insertWith Set.union
                                currDist
                                (Set.singleton nextSite)
                                result

                    in go visited' rst back' result'


distanceFrom :: (Int, Int) -> Int -> Set.Set (Int, Int)
distanceFrom (x,y) d = Set.fromList (
    [(x + d - c, y + c) | c <- [0..d]] ++ 
    [(x + d - c, y - c) | c <- [0..d]] ++
    [(x - (d-c), y + c) | c <- [0..d]] ++ 
    [(x - (d-c), y - c) | c <- [0..d]]
    )


howFar :: AdjMap -> Int -> Int -> Int
howFar m src dest = head [k | (k, v) <- Map.toList $ bfs src m, elem dest v]


part2 :: AdjMap -> Set.Set (Int, Int)
part2 m = Set.intersection (Set.intersection candidatesFromOne candidatesFromTwo) candidatesFromThree
    where candidatesFromOne = distanceFrom (47,30) (howFar m 1 2026)
          candidatesFromTwo = distanceFrom (29,59) (howFar m 2 2026)
          candidatesFromThree = distanceFrom (56,35) (howFar m 3 2026)


main :: IO ()
main = do
    print "hello"