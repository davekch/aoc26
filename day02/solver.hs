{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import qualified Data.Map as Map
import Data.Ord (comparing)
import AoC
import AoC.Utils
import AoC.CLI

type Parsed = [Color]
type Sol1 = Int
type Sol2 = Int

data Color = R | O | Y | G | B | V deriving (Show, Eq, Ord)
colorindices = Map.fromList (zip [R, O, Y, G, B, V] [0..])

parse :: String -> Parsed
parse = map (\c -> case c of
    'r' -> R
    'o' -> O
    'y' -> Y
    'g' -> G
    'b' -> B
    'v' -> V
    _ -> undefined
    )

distance :: Color -> Color -> Int
distance a b
    | a == b = 6
    | otherwise = ((colorindices Map.! b - colorindices Map.! a) + 6) `mod` 6

countSteps :: Color -> [Color] -> Int
countSteps _ [] = 0
countSteps pos (c:cs) = (distance pos c) + (countSteps c cs)

solve1 :: Parsed -> Sol1
solve1 = countSteps R

solve2 :: Parsed -> Sol2
solve2 = solve1 . reverse . sortBy (comparing (distance R))


testdata = [r|obbvb|]
testresult1 = 16
testdata2 = "roygbvroygbvroygbv"
testresult2 = 103

main = main' parse solve1 solve2 testdata testresult1 testresult2
