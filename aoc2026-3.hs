inputPath = "aoc2026-3-input.txt"

isTree grid x y = grid !! x !! y == '#'

checkSquare grid x y size = isTree grid x y && isTree grid (x + size - 1) y && isTree grid x (y + size - 1) && isTree grid (x + size - 1) (y + size - 1)

solve grid = sum [if checkSquare grid x y size then 1 else 0 | x <- [0..(gridSize-1)], y <- [0..(gridSize-1)], size <- [2..(maxSize x y)]]
    where
        gridSize = length $ grid !! 0
        maxSize x y = min (gridSize - x) (gridSize - y)

main :: IO()
main = readFile inputPath >>= putStrLn . show . solve . lines