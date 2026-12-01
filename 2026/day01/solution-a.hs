import Data.List

-- Given a list of numbers, eg. 1, 1, 2, 3, 4, 4, 5, 5
-- Identify the three most commonly occurring (1, 4, 5)
-- and multiply them together: 1 * 4 * 5 = 20

-- Count occurrences in a list
count :: Eq a => a -> [a] -> Int
count n hs = length $ filter (== n) hs

-- A tuple of values with how many times they appear in a list
toOccurrences :: Eq a => [a] -> [(a, Int)]
toOccurrences xs =
    let uqs = nub xs
        cts = map (`count` xs) uqs
    in zip uqs cts

parse :: String -> [Int]
parse input = map read $ lines input

solve :: [Int] -> Int
solve xs =
    let os = reverse $ sortOn snd $ toOccurrences xs
        vs = take 3 os
    in product $ map fst vs

-- Get the problem input, parse it, and solve the problem
-- And, because I literally forget every year:
--   stack runghc solution-a.hs < input.txt
main = do
    input <- getContents
    print $ solve $ parse input
