module MergeSort where

-- Each pass merges adjacent sorted runs. An unpaired run carries over.
mergeSort :: Ord a => [a] -> [a]
mergeSort xs = mergeAll (split xs)

split :: [a] -> [[a]]
split [] = []
split (x : xs) = [x] : split xs

mergeAll :: Ord a => [[a]] -> [a]
mergeAll [] = []
mergeAll [xs] = xs
mergeAll runs = mergeAll (mergePairs runs)

mergePairs :: Ord a => [[a]] -> [[a]]
mergePairs (xs : ys : rest) = merge xs ys : mergePairs rest
mergePairs rest = rest

merge :: Ord a => [a] -> [a] -> [a]
merge [] ys = ys
merge xs [] = xs
merge xs@(x : xt) ys@(y : yt)
    | x <= y = x : merge xt ys
    | otherwise = y : merge xs yt
