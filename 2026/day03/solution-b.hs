import Data.List

-- Fort part B we need to consider squares on an angle as well,
-- eg.
-- .#.
-- #.#
-- .#.  One square
-- or
-- .#.#
-- #.#.
-- .#.# Two squares (one angled, one straight)
--
-- We can redefined isSquare such that a group of points is square
-- if:
--    It's got a top-right corner    (slope is > 1)
--    It's got a bottom-left corner  (point exists with perpendicular slope)
--    It's got a bottom-right corner (???)

-- The char with its grid index, so we can traverse as a flat list
-- and keep the original grid position.
type Indexed = (Char, Int, Int)

-- The coords of one point relative to another
type Distance = (Int, Int)

-- Flatten and index each item in the grid
toIndexed :: [String] -> [Indexed]
toIndexed xss = concatMap insert $ zip [0..] (map (zip [0..]) xss)
    where insert (y, xs) = map (\x -> (snd x, fst x, y)) xs

-- Distance between two indexed points
getDistance :: Indexed -> Indexed -> Distance
getDistance (_, xa, ya) (_, xb, yb) = (xb - xa, yb - ya)

-- Convert an indexed grid to a set of relative distances
toDistances :: [Indexed] -> [[Distance]]
toDistances xs = map toDistance xs
    where toDistance x = map (getDistance x) $ filter (\a -> a /= x) xs

-- A point is square if:
--  It is a top-right corner
--  It has a sibling that's (y,x)
--  It has a sibling that's (x,x)
isSquare :: Distance -> [Distance] -> Bool
isSquare (x,y) sibs
    | y /= 0               = False
    | x < 0                = False
    | (y,x) `notElem` sibs = False
    | (x,x) `notElem` sibs = False
    | otherwise            = True

squares :: [String] -> [Distance]
squares xss = concat $ map subsquares distances
    where isCorner (c, _, _) = c == '#'
          distances = toDistances $ filter isCorner $ toIndexed xss
          subsquares ds = filter (flip isSquare ds) ds

parse :: String -> [String]
parse input = lines input

solve :: [String] -> Int
solve = length . squares

main = do
    input <- getContents
    print $ solve $ parse input
