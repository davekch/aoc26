{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import qualified Data.Map as M
import Data.Map (Map)
import qualified Data.Set as S
import Data.Set (Set)
import Control.Monad (msum)
import Debug.Trace
import Text.Parsec (
    Parsec,
    letter,
    char,
    string,
    digit,
    many1,
    (<|>),
    try,
    optional,
    )
import qualified Text.Parsec as P
import Data.Either (rights)
import AoC
import AoC.Utils
import AoC.CLI

type Parsed = [(String, Location)]
type Sol1 = String
type Sol2 = Maybe String

type Point = (Int, Int)
type Direction = (Int, Int)
data Location =
    Coordinate Point
    | Relative Direction String
    | Between String String
    -- this is only needed for part 2
    | NextTo String String
    deriving (Eq, Show)

-- define parsers
name = many1 letter
tuple = \x y -> (read x, read y)
point = tuple <$> many1 digit <* char ',' <*> many1 digit
-- signedInt :: Parsec String st String
signedInt =
    char '+' *> many1 digit
    <|> ((:) <$> char '-') <*> many1 digit
direction = tuple <$> signedInt <* char ',' <*> signedInt
location :: Parsec String st (String, Location)
location =
    try ((\n p -> (n, Coordinate p))     <$> name <* string " is at " <*> point)
    <|> try ((\n n2 n3 -> (n, Between n2 n3)) <$> name <* string " is between " <*> name <* string " and " <*> name)
    <|> (\n d n2 -> (n, Relative d n2))  <$> name <* string " is " <*> direction <* string " from " <*> name

parse :: String -> Parsed
parse = rights . map (P.parse location "") . lines

getCoordinate :: Map String Location -> String -> Point
getCoordinate instructions l = case (instructions M.! l) of
    Coordinate p         -> p
    Relative (dx, dy) l2 -> (x+dx, y+dy) where (x, y) = getCoordinate instructions l2
    Between l2 l3        -> ((x2 + x3) `div `2, (y2 + y3) `div` 2)
        where
            (x2, y2) = getCoordinate instructions l2
            (x3, y3) = getCoordinate instructions l3

showPoint :: Point -> String
showPoint (x, y) = show x ++ "," ++ show y

solve1 :: Parsed -> Sol1
solve1 parsed = showPoint $ getCoordinate (M.fromList parsed) "SHOVEL"


insertReverse :: Parsed -> Parsed
insertReverse [] = []
insertReverse (elem@(n, location):ls) = case location of
    Coordinate _         -> elem : insertReverse ls
    Relative (dx, dy) n2 -> (n2, Relative (-dx, -dy) n) : elem : insertReverse ls
    Between n2 n3        -> (n2, NextTo n n3) : (n3, NextTo n n2) : elem : insertReverse ls

parsedToMap :: Parsed -> Map String [Location]
parsedToMap [] = M.empty
parsedToMap ((n, l):ls) = M.insertWith (++) n [l] $ parsedToMap ls

maybeGetCoordinate :: Set String -> Map String [Location] -> String -> Maybe Point
maybeGetCoordinate seen locationmap name =
    if name `S.member` seen
    then trace ("loopexit on " ++ name) $ Nothing   -- if name is in seen it means we hit a loop
    else if name `M.member` locationmap
        then msum . map maybeGetCoordinate' $ traceWith (((name++": ")++) . show) (locationmap M.! name)
        else undefined
    where
        maybeGetCoordinate' :: Location -> Maybe Point
        maybeGetCoordinate' l = traceWith ((("figure out "++name++" by "++(show l)++": ")++) . show) $ case l of
            Coordinate p         -> Just p
            Relative (dx, dy) n2 -> (
                (\(x, y) -> (x+dx, y+dy))
                <$> maybeGetCoordinate newseen locationmap n2
                )
            Between n2 n3 -> (
                (\(x2,y2) (x3,y3) -> ((x2 + x3) `div `2, (y2 + y3) `div` 2))
                <$> maybeGetCoordinate newseen locationmap n2
                <*> maybeGetCoordinate newseen locationmap n3
                )
            NextTo n2 n3 -> (
                (\(x2,y2) (x3,y3) -> (x2 - (x3-x2), y2 - (y3-y2)))
                <$> maybeGetCoordinate newseen locationmap n2
                <*> maybeGetCoordinate newseen locationmap n3
                )
            where
                newseen = S.insert name seen


solve2 :: Parsed -> Sol2
solve2 parsed = showPoint <$> maybeGetCoordinate S.empty (parsedToMap $ insertReverse parsed) "X"


testcase_p1 = [r|A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
|]
testresult_p1 = "10185,13797"
testcases_p2 = [testcase_p1]
testresults_p2 = [Just ""]
test1 = test (solve1 . parse) testcase_p1 testresult_p1
test2 = testMany (solve2 . parse) testcases_p2 testresults_p2

main = main' parse solve1 solve2 test1 test2
