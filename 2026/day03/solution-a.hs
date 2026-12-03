import Data.List

-- Given a grid of dots (.) and hashes (#)
-- Determine how many squares can be drawn
-- between the hashes.
-- eg.
-- #..#
-- ....
-- #..#
-- Is one square
--
-- ###
-- ###
-- ###
-- Is five squares
--
-- #.###
-- .##.#
-- ##.##
-- .#.#.
-- .##.#
-- Is one square
--
-- Not every # is part of a square, so we probably
-- need to find matching vertical + diagonal #s for
-- every horizontal # + # combination we find.
-- Eg. at #...# we look for another # four space down
--     and then four spaces down + accross

-- We can try trimming to a target location and
-- identifying if all four corners are '#'
isSquare :: [String] -> Bool
isSquare []    = False
isSquare grid
    | length grid == 1        = False
    | head (head grid) == '.' = False
    | head (last grid) == '.' = False
    | last (head grid) == '.' = False
    | last (last grid) == '.' = False
    | otherwise               = True

-- Trim a grid from the right-hand side
trim_r :: Int -> [String] -> [String]
trim_r 0 xxs = xxs
trim_r _ []  = []
trim_r n (x:xs) = (reverse $ drop n $ reverse x) : (trim_r n xs)

-- Trim a grid from the left-hand side
trim_l :: Int -> [String] -> [String]
trim_l 0 xxs = xxs
trim_l _ []  = []
trim_l n (x:xs) = drop n x : (trim_l n xs)

-- Trim a grid from the bottom
trim_b :: Int -> [String] -> [String]
trim_b 0 xxs = xxs
trim_b _ []  = []
trim_b n xxs = reverse $ drop n $ reverse xxs

-- Make an irregular grid square
square :: [String] -> [String]
square []  = []
square [x] = [x]
square y@(x:xs)
    | (x_diff == 0) && (y_diff == 0) = y
    | x_diff > 0 = square $ x : (trim_l x_diff xs)
    | y_diff > 0 = trim_b y_diff y
    | otherwise  = trim_r (abs y_diff) y
    where x_diff = length (head xs) - length x
          y_diff = length y - length x

-- Count subsquares in a square set
countSubsquares :: [String] -> Int
countSubsquares [ ] = 0
countSubsquares [_] = 0
countSubsquares xxs
    | isSquare xxs = (countSubsquares $ trim_r 1 $ trim_b 1 xxs) + 1
    | otherwise    = (countSubsquares $ trim_r 1 $ trim_b 1 xxs)
    

-- Count how many squares are in a grid
countSquares :: [String] -> Int
countSquares [ ] = 0
countSquares [_] = 0
countSquares y@(x:xs)
    | length x < 2 = countSquares xs
    | otherwise    = countSubsquares trimmed + countSquares (tail x : xs)
    where trimmed = square y
    

parse :: String -> [String]
parse input = lines input

solve :: [String] -> Int
solve = countSquares

main = do
    input <- getContents
    print $ solve $ parse input
