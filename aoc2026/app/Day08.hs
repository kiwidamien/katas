module Main (main) where

import Data.Foldable (foldl')

exampleSeed = "abcde"

extend :: String -> Int -> String
extend seed n = let sub = take n $ drop (n-1) seed in seed ++ (reverse sub)

generatePassword :: String -> Int -> Int -> String
generatePassword seed nStart nLength = take nLength $ drop (nStart - 1) infiniteString
  where infiniteString = foldl' extend seed [1..nStart]

-- | Exact integer square root: largest integer r such that r * r <= n.
isqrt :: Integer -> Integer
isqrt 0 = 0
isqrt n = go n
  where
    go x =
      let y = (x + n `div` x) `div` 2
      in if y >= x then x else go y

-- | Traces a 1-based index backward until it lands within the initial seed.
traceIndex :: Integer -> Integer -> Integer
traceIndex seedLen i
  | i <= seedLen = i
  | otherwise    = traceIndex seedLen prevI
  where
    offsetFromSeed = i - seedLen
    -- Solve N*(N-1)/2 < offsetFromSeed <= N*(N+1)/2
    -- Using N = floor((1 + isqrt(8 * offsetFromSeed - 7)) / 2)
    n = (1 + isqrt (8 * offsetFromSeed - 7)) `div` 2
    prevLen = seedLen + (n * (n - 1)) `div` 2
    k = i - prevLen - 1
    prevI = (2 * n - 1) - k

-- | Extracts the password given a seed, 1-based start index, and length.
solvePassword :: String -> Integer -> Integer -> String
solvePassword seed start len =
  [ seed !! fromIntegral (traceIndex seedLen i - 1)
  | i <- [start .. start + len - 1]
  ]
  where
    seedLen = fromIntegral (length seed)

    
main :: IO ()
main = do
    print "hi"