module Main (main) where

example = "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"


isMatch :: Char -> Char -> Bool
isMatch '?' _ = True
isMatch _ '?' = True
isMatch a b = (a==b)


doesPrefixGenerate :: String -> Int -> Bool 
doesPrefixGenerate seq firstN = all (\(a, b) -> isMatch a b) $ zip seq (drop firstN seq)


minPrefixToGenerate :: String -> Int 
minPrefixToGenerate seq = head [n | n<-[1..], doesPrefixGenerate seq n]


main :: IO ()
main = do
    raw <- readFile "inputs/day04.txt"
    let value = minPrefixToGenerate [c | c <- raw, c /= '\n']
    print value