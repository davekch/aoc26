{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import qualified Data.Map as Map
import Data.Ord (comparing)
import AoC
import AoC.Utils
import AoC.CLI

type Color = Char
type Parsed = [Color]
type Sol1 = Int
type Sol2 = Int

colorindices = Map.fromList (zip "roygbv" [0..])

parse :: String -> Parsed
parse = id

distance :: Color -> Color -> Int
distance a b
    | a == b = 6
    | otherwise = ((colorindices Map.! b - colorindices Map.! a) + 6) `mod` 6

countSteps :: Color -> [Color] -> Int
countSteps _ [] = 0
countSteps pos (c:cs) = (distance pos c) + (countSteps c cs)

solve1 :: Parsed -> Sol1
solve1 = countSteps 'r'

solve2 :: Parsed -> Sol2
solve2 = solve1 . reverse . sortBy (comparing (distance 'r'))


testdata = [r|obbvb|]
testresult1 = 16
testdata2 = "roygbvroygbvroygbv"
testresult2 = 103
test1 = test (solve1 . parse) testdata testresult1
test2 = test (solve2 . parse) testdata2 testresult2

main = main' parse solve1 solve2 test1 test2
