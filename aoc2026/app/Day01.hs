module Main (main) where

import qualified Utils (someFunc)

main :: IO ()
main = do
  putStrLn "Hello, Haskell!"
  Utils.someFunc
