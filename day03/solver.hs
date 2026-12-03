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


parse' :: Parsed -> [(Int, Int)]
parse' parsed = concat $ [map (,i) line | (i,line) <- zip [0..] parsed]

findSquare' :: [(Int, Int)] -> (Int, Int) -> (Int, Int) -> Int
-- assumes x2 > x1, y2 > y1
findSquare' trees (x1,y1) (x2,y2)
    | p1' `elem` trees && p2' `elem` trees = 1
    | otherwise = 0
    where
        p1' = (x1 - (y2-y1), y1 + (x2-x1))
        p2' = (x2 - (y2-y1), y2 + (x2-x1))

solve2 :: Parsed -> Sol2
solve2 parsed = sum . map (uncurry (findSquare' parsed')) $ [((x1,y1), (x2,y2)) | (x1,y1) <- parsed', (x2,y2) <- parsed', x2>x1, y2>=y1]
    where
        parsed' = parse' parsed


testdata = [r|#.#.#
.....
#.#.#
.....
#.#.#
|]
testresult1 = 5
testresult2 = 0

main = main' parse solve1 solve2 testdata testresult1 testresult2
