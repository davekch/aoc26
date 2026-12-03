{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import Data.Function (on)
import qualified Data.Map as Map
import AoC
import AoC.Utils
import AoC.CLI

type Parsed = [(Int, Int)]
type Sol1 = Int
type Sol2 = Int

parse :: String -> Parsed
parse = sortBy (compare `on` snd) . Map.toList . counter . map read . lines

solve1 :: Parsed -> Sol1
solve1 = product . take 3 . map fst . reverse

solve2 :: Parsed -> Sol2
solve2 = product . take 3 . map fst


testdata = [r|57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
|]
testresult1 = 186276
testresult2 = 193050
test1 = test (solve1 . parse) testdata testresult1
test2 = test (solve2 . parse) testdata testresult2

main = main' parse solve1 solve2 test1 test2
