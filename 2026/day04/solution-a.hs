import Data.List

-- Given a list of strings, eg.
--   rgbrgbrgbr
--   ?rv
--   o??v???y
--
--   Find the shortest repeating substring, treating
--   ? as a wildcard.
--
--   eg. rgbrgbrgbr -> rgb
--       ?rv        -> vr
--       o??v???y   -> ovyvo
--
-- I think what we can do is segment the string, and
-- for each segment, apply it to the other segments
-- to see if the letters match or are wildcard. The
-- shortest segment is our answer.
--
-- eg. o??v???y
-- Segment 1 (o) fails at (v)
-- Segment 2 (o?) becomes (ov) at (?v), fails at (?y)
-- Segment 3 (o??) fails at (v??)
-- Segment 4 (o??v) fails at (???y)
-- Segment 5 (o??v?) becomes (o?yv?) at (??y) and succeeds
--
-- eg. ?rv
-- Segment 1 (?) becomes (r) at (r), fails at (v)
-- Segment 2 (?r) becomes (vr) at (v) and succeeds

parse :: String -> [String]
parse input = lines input

solve :: [String] -> Int
solve xs = sum $ map length substrings
    where substrings = xs

main = do
    input <- getContents
    print $ solve $ parse input
