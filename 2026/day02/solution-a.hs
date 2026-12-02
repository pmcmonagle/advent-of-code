import Data.List

-- Given a repeating pattern (roygbv) and set of instructions
-- eg. 'obbvb', count the distance travelled by stepping from
-- current position to the next instance of the current
-- instruction until all instructions have been executed.
--
-- Examples
-- obbvb:  16
-- roygbv: 11
-- vbgyor: 30
-- vvvvvv: 35

-- It's not possible to step more than one pattern length
-- so if we just repeat the pattern twice we can drop until
-- the current position, take until the target, and get
-- the length
pattern = "roygbvroygbv"

-- Get the distance from current (c) to target (t)
step :: Char -> Char -> Int
step c t = (+ 1) . length $ takeWhile (/= t) $ tail $ dropWhile (/= c) pattern

walk :: Char -> String -> Int
walk _ [] = 0
walk c (t:xs) = (step c t) + (walk t xs)

-- Just strip the \n
parse :: String -> String
parse input = head $ lines input

solve :: String -> Int
solve input = walk 'r' input

main = do
    input <- getContents
    print $ solve $ parse input
