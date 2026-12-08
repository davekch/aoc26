{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import Data.List.Split (splitOn)
import AoC
import AoC.Utils
import AoC.CLI

type Parsed = PassParams
type Sol1 = String
type Sol2 = String

data PassParams = PassParams String Int Int deriving Show

parse :: String -> Parsed
parse input = PassParams seed start len
    where
        ls = lines input
        seed = last $ splitOn ": " (ls!!0)
        start = read . last $ splitOn ": " (ls!!1)
        len = read . last $ splitOn ": " (ls!!2)

algo' :: Int -> String -> String
algo' n pass = pass ++ (reverse . take n . drop (n-1) $ pass)

algo :: PassParams -> Int -> String -> String
algo params@(PassParams seed _ _) 1 "" = algo params 2 (algo' 1 seed)
algo params@(PassParams _ start len) n pass
    | length pass >= (start + len) = take len . drop (start-1) $ pass
    | otherwise = algo params (n+1) $ algo' n pass

solve1 :: Parsed -> Sol1
solve1 params = algo params 1 ""

solve2 :: Parsed -> Sol2
solve2 (PassParams seed start len) = algo (PassParams seed (start + 100000000000000) len) 1 ""


testcases_p1 = [[r|Seed: abcde
Password start: 60
Password length: 8
|]]
testresults_p1 = ["dceacbed"]
testcases_p2 = testcases_p1
testresults_p2 = ["edebcaac"]
test1 = testMany (solve1 . parse) testcases_p1 testresults_p1
test2 = testMany (solve2 . parse) testcases_p2 testresults_p2

main = main' parse solve1 solve2 test1 test2
