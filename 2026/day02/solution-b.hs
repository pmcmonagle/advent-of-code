import Data.List

-- Given a repeating pattern (roygbv) and set of instructions
-- eg. 'obbvb', count the distance travelled by stepping from
-- current position to the next instance of the current
-- instruction until all instructions have been executed.
--
-- THEN rearrange the instruction pattern such that it creates
-- the longest possible walk distance
--
-- Examples
-- rybryb -> rrbbyy = 32
-- vrvbvg -> rvvvbg = 33
-- groovyyoyo -> ?? = 55
--
-- At a glance this requires permutations, but actually with
-- only 6 letters there's a predictable order:
-- rrr vvv bbb ggg yyy ooo
--
-- The furthest from the starting r is the next r. Then it's
-- just the pattern backwards

-- Pattern
pattern = "roygbvroygbv"

-- Get the distance from current (c) to target (t)
step :: Char -> Char -> Int
step c t = (+ 1) . length $ takeWhile (/= t) $ tail $ dropWhile (/= c) pattern

walk :: Char -> String -> Int
walk _ [] = 0
walk c (t:xs) = (step c t) + (walk t xs)

-- roygbvroygbv -> rrvvbbggyyoo
sortInstructions :: String -> String
sortInstructions instructions =
    let rs = filter (== 'r') instructions
        os = filter (== 'o') instructions
        ys = filter (== 'y') instructions
        gs = filter (== 'g') instructions
        bs = filter (== 'b') instructions
        vs = filter (== 'v') instructions
    in rs ++ vs ++ bs ++ gs ++ ys ++ os

-- Just strip the \n
parse :: String -> String
parse input = head $ lines input

solve :: String -> Int
solve input = walk 'r' $ sortInstructions input

main = do
    input <- getContents
    print $ solve $ parse input
