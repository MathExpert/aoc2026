import Data.Map (Map, fromList, (!))
import Data.List (sortOn, elemIndex)
import Data.Maybe (fromJust)

input1 = "vvvvvv"
input2 = "roygbvroygbvroygbv"

table = fromList [((ws !! i, ws !! j), (dist i j)) | i <- [0..5], j <- [0..5]]
  where
    ws = "roygbv"
    dist x y = let h = (5 * x + y) `mod` 6 in (if h == 0 then 6 else h)

calcDist s = sum [table ! makeKey (drop i s') | i <- [0..(length s' - 2)]]
  where
    s' = "r" ++ s
    makeKey (h1:h2:xs) = (h1,h2)

calcMaxDist = calcDist . sortOn (fromJust . flip elemIndex "rvbgyo")

main :: IO ()
main = putStr $ show $ [calcDist input1, calcMaxDist input2]
