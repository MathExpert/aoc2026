import qualified Data.Map as Map 
import Data.Map ((!))
import Data.Char (isLetter, isDigit)
import Control.Applicative ((<|>))
import Text.ParserCombinators.ReadP
import GHC.ExecutionStack (Location)

inputName = "aoc2026-7.txt"

data Node = Node String
    deriving Show

data Instruction = Between Node Node Node | Location Node (Int, Int) | Relative Node (Int, Int) Node 
    deriving Show

nodeP :: ReadP Node
nodeP = munch1 isLetter >>= return . Node

coordP :: ReadP Int
coordP = do
    sign <- munch (flip elem "-+")
    n <- munch1 isDigit
    return $ read $ (if sign == "-" then "-" else "") ++ n

betweenP :: ReadP Instruction
betweenP = do
    node1 <- nodeP
    string " is between "
    node2 <- nodeP
    string " and "
    node3 <- nodeP
    return $ Between node1 node2 node3

locationP :: ReadP Instruction
locationP = do
    node <- nodeP
    string " is at "
    x <- coordP
    string ","
    y <- coordP
    return $ Location node (x, y)

relativeP :: ReadP Instruction
relativeP = do
    node1 <- nodeP
    string " is "
    x <- coordP
    string ","
    y <- coordP
    string " from "
    node2 <- nodeP
    return $ Relative node1 (x, y) node2

instructionP = betweenP <|> locationP <|> relativeP

parseLine :: String -> Instruction
parseLine = fst . head . readP_to_S (instructionP <* eof)

-- A is at 10606,13707
-- B is +17,-161 from A
-- SHOVEL is between F and C
-- D is between E and B

nodeRoot :: Instruction -> String
nodeRoot (Between (Node s) _ _) = s
nodeRoot (Relative (Node s) _ _) = s
nodeRoot (Location (Node s) _) = s

makeMap :: [Instruction] -> Map.Map String Instruction
makeMap ins = foldl (\m i -> Map.insert (nodeRoot i) i m) Map.empty ins

locate :: Instruction -> Map.Map String Instruction -> (Int, Int)
locate (Location _ coords) _ = coords
locate (Between _ (Node s1) (Node s2)) m = (div (x1 + x2) 2, div (y1 + y2) 2) 
    where
        (x1, y1) = locate (m ! s1) m
        (x2, y2) = locate (m ! s2) m
locate (Relative _ (x,y) (Node s)) m = (x + x1, y + y1)
    where (x1, y1) = (locate (m ! s) m)

findNode n m = locate (m ! n) m

mapFromLines = makeMap . map parseLine

solve1 = findNode "SHOVEL" . mapFromLines

main :: IO()
main = readFile inputName >>= putStrLn . show . solve1 . lines