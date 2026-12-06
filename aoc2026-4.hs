import Data.Char (isSpace)
import Control.Monad (foldM)

inputFile = "aoc2026-4-input.txt"

slotChar (u,d)
    | u == '?' = Just d
    | d == '?' = Just u
    | u /= d = Nothing
    | otherwise = Just d

slotString :: [Char] -> [Char] -> Maybe [Char]
slotString part candidate = mapM slotChar (zip part candidate)

takeDef 0 _ = []
takeDef n [] = replicate n '?'
takeDef n (x:xs) = x : takeDef (n-1) xs 

chunk [] _ = []
chunk line size = (takeDef size prev) : chunk next size
    where (prev, next) = splitAt size line

trySize :: Int -> [Char] -> Maybe [Char]
trySize size line = foldM slotString (replicate size '?') (chunk line size)

solveOne :: [Char] -> Int
solveOne line = solveOne' 1 (trySize 1 line)
    where
        solveOne' size Nothing = solveOne' (size + 1) (trySize (size + 1) line)
        solveOne' size (Just answer) = size

solveMany :: [[Char]] -> Int
solveMany = sum . map solveOne

main :: IO()
-- main = readFile inputFile >>= putStrLn . show . solveMany . lines
main = readFile inputFile >>= putStrLn . show . solveOne . (filter (not . isSpace))
