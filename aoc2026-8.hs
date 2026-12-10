expandNaive :: [a] -> [a]
expandNaive s = concat [apdx s n | n <- [0..]]
    where
        apdx s 0 = s
        apdx s n = reverse $ take n $ drop (n - 1) (expand' s (n-1))
        expand' s n =  concat [apdx s i | i <- [0..n]]
                   
solveNaive :: Int -> Int -> [a] -> [a]
solveNaive len start s = take len $ drop (start - 1) $ expandNaive s

nthChar s i = if i < len then s !! i else nthChar s lefterIndex
    where
        len = length s
        step = floor $ 0.5 * (1 + (sqrt (1 + 8 * fromIntegral (i - len))))
        lefterIndex = truncate $ 0.5 * (fromIntegral step) ^ 2 + 1.5 * (fromIntegral step) + fromIntegral (len - i - 2)

solve s start l = [nthChar s i | i <- [start-1..start+l-2]]