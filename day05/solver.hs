{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import Text.Parsec (
    Parsec,
    between,
    char,
    string,
    digit,
    many1,
    oneOf,
    (<|>),
    try,
    optional,
    )
import qualified Text.Parsec as P
import Data.Either (fromRight)
import qualified Data.Set as Set
import AoC
import AoC.Utils
import AoC.CLI

type Parsed = [Button]
type Sol1 = Int
type Sol2 = Int

data Button =
    Append Int
    | Mult Int
    | Div Int
    | Replace Int Int
    | Oct
    | Bksp
    deriving (Show, Eq)

brackets = between (char '[') (char ']')
literal = read <$> many1 digit
button :: Parsec String st Button
button = brackets (
    try (Replace <$> literal <* string "->" <*> literal)
    <|> Append <$> literal
    <|> (\o -> if o=='*' then Mult else Div) <$> oneOf "*/" <*> literal
    <|> Oct <$ string "oct"
    <|> Bksp <$ string "bksp"
    )
buttons = many1 (button <* optional (char ' '))


parse :: String -> Parsed
parse = fromRight [] . P.parse buttons ""

press :: Int -> Button -> Int
press x (Append y) = 10*x + y
press x (Mult y) = x * y
press x (Div y) = x `div` y
press x (Replace a b) = fromBaseCoefficients 10 $ map (\c -> if c == a then b else c) (baseCoefficients 10 x)
press x Oct = fromBaseCoefficients 10 $ baseCoefficients 8 x
press x Bksp = x `div` 10

pressSequence :: [Button] -> Int
pressSequence = foldl press 0

solve1 :: Parsed -> Sol1
solve1 parsed = sum $ foldl Set.union Set.empty [
    foldl (flip Set.insert) Set.empty [pressSequence s | s <- sequence (replicate n parsed)]
    | n <- [0..3]
    ]


press' x button = if new > 9999 then x else new
    where
        new = press x button

tryAllButtons :: Parsed -> Set.Set Int -> [Int] -> Set.Set Int
tryAllButtons _ seen [] = seen
tryAllButtons buttons seen (q:queue) = tryAllButtons buttons newseen newqueue
    where
        currentseen = [press' q btn | btn <- buttons]
        new = filter (not . (flip Set.member seen)) currentseen
        newseen = Set.union seen (Set.fromList new)
        newqueue = queue ++ new


solve2 :: Parsed -> Sol2
solve2 parsed = sum $ tryAllButtons parsed Set.empty [0]


-- test intermediate
tstcases = ["[9][oct][bksp]", "[9][/2][/2]", "[9][/2]", "[9][oct][/2]", "[9][*9][bksp]", "[9]", "[9][oct]", "[9][oct][oct]", "[9][/2][*9]", "[9][*9][/2]", "[9][9][/2]", "[9][*9]", "[9][*9][1->9]", "[9][9]", "[9][oct][9]", "[9][*9][oct]", "[9][9][oct]", "[9][*9][*9]", "[9][*9][9]", "[9][9][*9]", "[9][9][9]"]
tstresults = [1, 2, 4, 5, 8, 9, 11, 13, 36, 40, 49, 81, 89, 99, 119, 121, 143, 729, 819, 891, 999]
tst = testMany (pressSequence . parse) tstcases tstresults

testcases_p1 = ["[9] [*9] [/2] [1->9] [oct] [bksp]"]
testresults_p1 = [4268]
testcases_p2 = testcases_p1
testresults_p2 = [35332647]
test1 = testMany (solve1 . parse) testcases_p1 testresults_p1
test2 = testMany (solve2 . parse) testcases_p2 testresults_p2

main = main' parse solve1 solve2 test1 test2
