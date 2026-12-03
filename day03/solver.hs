{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import qualified Data.Set as Set
import AoC
import AoC.Utils
import AoC.CLI

type Point = (Int, Int)
type Parsed = Set.Set Point  -- use a set because we need to check membership often
type Sol1 = Int
type Sol2 = Int

parse :: String -> Parsed
parse = Set.fromList . concat . map (indexTrees 0) . zip [0..] . lines
    where
        indexTrees _ (_, "") = []
        indexTrees x (y, (c:cs))
            | c == '#' = (x,y) : (indexTrees (x+1) (y, cs))
            | otherwise = indexTrees (x+1) (y, cs)

-- assumes x2 > x1, y2 >= y1; returns 1 if the two points span a square with two other points in the data, else 0
findSquare :: Parsed -> Point -> Point -> Int
findSquare trees (x1,y1) (x2,y2)
    | p1' `Set.member` trees && p2' `Set.member` trees = 1
    | otherwise = 0
    where
        p1' = (x1 - (y2-y1), y1 + (x2-x1))
        p2' = (x2 - (y2-y1), y2 + (x2-x1))

-- takes a list of (point, point) and counts how many of these pairs span a square
findSquares :: Parsed -> [(Point, Point)] -> Int
findSquares parsed = sum . map (uncurry (findSquare parsed))

solve1 :: Parsed -> Sol1
solve1 parsed = findSquares parsed [((x1,y1), (x2,y2)) | (x1,y1) <- parsedl, (x2,y2) <- parsedl, x2>x1, y2==y1]
    where
        parsedl = Set.toList parsed  -- the `x <- ls` syntax only works on lists

solve2 :: Parsed -> Sol2
solve2 parsed = findSquares parsed [((x1,y1), (x2,y2)) | (x1,y1) <- parsedl, (x2,y2) <- parsedl, x2>x1, y2>=y1]
    where
        parsedl = Set.toList parsed


testcases_p1 = [
    [r|#.###
.##.#
##.##
.#.#.
.##.#
|],
    [r|#...#..
.......
..#...#
.......
#...#..
.......
..#...#
|],
    [r|#.#.#
.....
#.#.#
.....
#.#.#
|],
    [r|#####
#####
#####
#####
#####
|]
    ]
testresults_p1 = [1, 2, 5, 30]
testcases_p2 = [
    [r|#...#
.....
.....
.....
#...#
|],
    [r|..#..
.....
#...#
.....
..#..
|],
    [r|....#..
.......
#......
.......
......#
.......
..#....
|],
    [r|..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
|],
    [r|#######
#######
#######
#######
#######
#######
#######
|]
    ]
testresults_p2 = [1, 1, 1, 6, 196]
test1 = testMany (solve1 . parse) testcases_p1 testresults_p1
test2 = testMany (solve2 . parse) testcases_p2 testresults_p2

main = main' parse solve1 solve2 test1 test2
