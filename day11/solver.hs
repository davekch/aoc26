{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import Text.Parsec ( Parsec
    , many1
    , digit
    , string
    , optional
    , char
    , (<|>)
    , try
    )
import qualified Text.Parsec as P
import Data.Either (rights)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Range (Range(..), Bound(..), BoundType(..), (+=+))
import Debug.Trace
import AoC
import AoC.Utils
import AoC.CLI

type Parsed = [Expression]
type Sol1 = Int
type Sol2 = Int

data Comparison = Lt Int | Gt Int deriving (Eq, Show)
data Expression =
    Literal Int
    | Acc
    | Add Expression Expression
    | Sub Expression Expression
    | Condition Expression Comparison
    deriving (Show, Eq)

int = read <$> (many1 digit <|> ((:) <$> char '-') <*> many1 digit)
literal = Literal <$> int
accP = Acc <$ string "acc"
add = Add <$> (literal <|> accP) <* string " + " <*> (literal <|> accP)
sub = Sub <$> (literal <|> accP) <* string " - " <*> (literal <|> accP)
lt = Lt <$ string "if acc < " <*> int
gt = Gt <$ string "if acc > " <*> int
condition = Condition <$> (try add <|> sub) <* char ' ' <*> (try lt <|> gt)

expr :: Parsec String st Expression
expr = string "acc = " *> (try condition <|> (try add <|> sub))

parse :: String -> Parsed
parse = rights . map (P.parse expr "") . lines

eval :: Int -> Expression -> Int
eval _   (Literal x) = x
eval acc Acc = acc
eval acc (Add x y) = (eval acc x) + (eval acc y)
eval acc (Sub x y) = (eval acc x) - (eval acc y)
eval acc (Condition x (Lt y)) = if acc < y then eval acc x else acc
eval acc (Condition x (Gt y)) = if acc > y then eval acc x else acc

solve1 :: Parsed -> Sol1
solve1 = foldl eval 2026


evalReverse :: Int -> Expression -> Set Int
evalReverse _   (Literal x) = S.fromList [x]
evalReverse acc Acc = S.fromList [acc]
evalReverse acc (Add  Acc        (Literal y)) = S.fromList [acc - y]
evalReverse acc (Add (Literal x)  Acc)        = S.fromList [acc - x]
evalReverse acc (Sub Acc         (Literal y)) = S.fromList [acc + y]
evalReverse acc (Sub (Literal x) Acc)         = S.fromList [x - acc]
evalReverse acc (Condition x (Lt y)) = S.union (S.filter (<y) (evalReverse acc x)) (S.fromList $ filter (>=y) [acc])
evalReverse acc (Condition x (Gt y)) = S.union (S.filter (>y) (evalReverse acc x)) (S.fromList $ filter (<=y) [acc])

cardinality :: Integral a => Range a -> a
cardinality (SingletonRange _) = 1
cardinality (SpanRange (Bound lo Inclusive) (Bound hi Inclusive)) = max 0 (hi - lo + 1)

solve2 :: Parsed -> Sol2
solve2 = undefined -- length . foldr (\ex acs -> traceShow (ex, length acs) $ foldl S.union S.empty $ S.map ((flip evalReverse) ex) acs) (S.fromList [2026])


testcase_p1 = [r|acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359
|]
testresult_p1 = 3545
testcase_p2 = testcase_p1
testresult_p2 = 40
test1 = test (solve1 . parse) testcase_p1 testresult_p1
test2 = test (solve2 . parse) testcase_p2 testresult_p2

main = main' parse solve1 solve2 test1 test2
