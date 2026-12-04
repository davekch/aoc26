{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import Data.List.Split (chunksOf)
import Control.Monad (foldM, msum)
import Data.Maybe (catMaybes, fromJust)
import AoC
import AoC.Utils
import AoC.CLI

type Color = Char
type Barcode = [Color]
type Parsed = [Barcode]
type Sol1 = Int
type Sol2 = Int

parse :: String -> Parsed
parse = lines

matchColor :: Color -> Color -> Bool
matchColor a b = (a == b) || (a == '?') || (b == '?')

matchCode :: Barcode -> Barcode -> Bool
matchCode a b = and $ zipWith matchColor a b

reduceCodes :: Barcode -> Barcode -> Maybe Barcode
reduceCodes code1 code2 = sequence $ zipWithLong Just (\a b ->
        if a == '?' then Just b
        else if b == '?' then Just a
        else if a == b then Just a
        else Nothing
    ) code1 code2

stack :: Int -> Barcode -> Maybe Barcode
stack n code = foldM reduceCodes (take n code) (chunksOf n code)


solve1 :: Parsed -> Sol1
solve1 parsed = sum . catMaybes $ [fmap length (msum [stack n code | n<-[1..]]) | code <- parsed]

solve2 :: Parsed -> Sol2
solve2 parsed = fromJust . fmap length $ msum [stack n (concat parsed) | n <- [1..]]


testcases_p1 = [[r|rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
|]]
testresults_p1 = [16]
testcase_p2 = [r|rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
|]
testresult_p2 = 16
test1 = testMany (solve1 . parse) testcases_p1 testresults_p1
test2 = test (solve2 . parse) testcase_p2 testresult_p2

main = main' parse solve1 solve2 test1 test2
