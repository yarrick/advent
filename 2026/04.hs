import Data.List

process codes = map show [sum $ map mincode codes, mincode $ concat codes]
    where mincode str = head $ filter (\n -> chunk (take n (repeat [])) str) [1..]

chunk gs str
    | length str == 0 = all single gs
    | not (all single gs) = False
    | otherwise = chunk (combine next gs) (drop (length gs) str)
    where single cs = length (group $ sort $ filter (/='?') cs) <= 1
          next = take (length gs) str
          combine [] gs = gs
          combine (n:ns) (g:gs) = (n:g) : combine ns gs

main :: IO ()
main = interact (unlines . process . lines)
