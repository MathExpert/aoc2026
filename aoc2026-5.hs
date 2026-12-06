import Data.Char (isDigit, intToDigit)
import Data.List (groupBy, elemIndex)
import Data.Maybe (fromJust)
import Data.Set qualified
import Numeric (showOct)

inputFile = "aoc2026-5-input.txt"

data Op = Num Int | Mul Int | Div Int | Repl Int Int | Bksp | Oct
    deriving Show

readInt :: String -> Int
readInt s = read s

parseOne :: String -> Op
parseOne word
    | word' == "bksp" = Bksp
    | word' == "oct" = Oct
    | head word' == '*' = Mul $ readInt (tail word')
    | head word' == '/' = Div $ readInt (tail word')
    | elem '-' word' = let (w1,w2) = splitAt (fromJust $ elemIndex '-' word') word'
                       in Repl (readInt w1) (readInt $ drop 2 w2)
    | otherwise = Num $ readInt word'
    where
        word' = filter (flip notElem "[]") word

applyOp :: Op -> Int -> Int
applyOp (Num v) 0 = v
applyOp (Num v) n = (n * 10) + v
applyOp (Mul v) n = n * v
applyOp (Div v) n = n `div` v 
applyOp (Bksp) 0 = 0
applyOp (Bksp) n = n `div` 10
applyOp (Oct) n = readInt (showOct n "")
applyOp (Repl v1 v2) n = readInt $ map (\c -> if c == (intToDigit v1) then intToDigit v2 else c) (show n)

applyOpLimit op n lim = if length (show result) <= lim
                        then Just result
                        else Nothing
    where result = applyOp op n

parseOps :: String -> [Op]
parseOps line = [parseOne word | word <- words line]

applyOps ops n = foldl (flip applyOp) n ops

getNums1 ops = Data.Set.fromList [applyOps [x] 0 | x <- ops]
getNums2 ops = Data.Set.fromList [applyOps [x,y] 0 | x <- ops, y <- ops]
getNums3 ops = Data.Set.fromList [applyOps [x,y,z] 0 | x <- ops, y <- ops, z <- ops]

solve inp = sum $ Data.Set.unions [getNums1 ops, getNums2 ops, getNums3 ops]
    where ops = parseOps inp

main :: IO()
main = readFile inputFile >>= putStrLn . show . solve