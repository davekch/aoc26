{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import AoC
import AoC.Utils
import AoC.CLI

type Parsed = [[Int]]
type Sol1 = Int
type Sol2 = Int

parse :: String -> Parsed
parse = map (indexTrees 0) . lines
    where
        indexTrees _ "" = []
        indexTrees i (c:cs)
            | c == '#' = i : (indexTrees (i+1) cs)
            | otherwise = indexTrees (i+1) cs

-- takes a pair of tree indices in a line at index j and returns 1 for square, 0 for no square
findSquare :: Parsed -> Int -> (Int, Int) -> Int
findSquare parsed j (a, b)
    | j' >= length parsed = 0
    | a `elem` lowerrow && b `elem` lowerrow = 1
    | otherwise = 0
    where
        j' = b - a + j
        lowerrow = parsed !! j'

solve1 :: Parsed -> Sol1
solve1 parsed = sum . map sum $ [map (findSquare parsed j) row | (j, row) <- zip [0..] (map combine parsed)]
    where
        combine ls = [(a,b) | a<-ls, b<-ls, a<b]

solve2 :: Parsed -> Sol2
solve2 parsed = undefined


testdata = [r|#.#.#
.....
#.#.#
.....
#.#.#
|]
testresult1 = 5
testresult2 = 0

main = main' parse solve1 solve2 testdata testresult1 testresult2
