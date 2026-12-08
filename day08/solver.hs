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

-- given the index in the expanded string, return the step number
-- that produced the letter at this index
-- makes use of sum_i^N = N(N+1)/2
stepFromIndex :: String -> Int -> Int
stepFromIndex seed i = ceiling $ (-1 + sqrt (fromIntegral (1 + 8 * (i - length seed)))) / 2

-- get the nth letter in the string constructed from seed
extendedAt :: String -> Int -> Char
extendedAt seed n
    | n - 1 < length seed = seed !! (n - 1)
    | otherwise = extendedAt seed n'
    where
        step = stepFromIndex seed n
        relativeIndex = n - (length seed + step * (step - 1) `div` 2)
        -- relativeIndex is the index of the letter in the substring that is added at this step
        -- eg in step 3:
        -- abcdeacb
        --   ^^^   vvv
        -- abcdeacbedc
        --          ^--- this right here has relativeIndex 2
        -- it is at n - (length + sum of integers up to step - 1)
        -- then find the index n' of where this letter came from (example above: the middle c above `^^^`)
        n' = step + step - relativeIndex

solve1 :: Parsed -> Sol1
solve1 (PassParams seed start len) = foldr (:) "" $ map (extendedAt seed) [start..start+len-1]

solve2 :: Parsed -> Sol2
solve2 (PassParams seed start len) = foldr (:) "" $ map (extendedAt seed) [start+100000000000000..start+100000000000000+len-1]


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
