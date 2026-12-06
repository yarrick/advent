import Data.Char
import Data.List
import qualified Data.Set as S
import Text.Printf

data Button = Push Int | Mult Int | Div Int | Swap Int Int | Octal | Backspace deriving (Show, Eq, Ord)

process bs = map (show.sum) [part1, part2]
    where fromzero = filter (\b -> (eval 0 b) /= 0) bs
          triples = [ a:b | a <- fromzero, b <- [ [a,b] | a <- bs, b <- bs] ]
          part1 = nub $ map (foldl eval 0) triples
          part2 = S.toList $ reachable bs (S.fromList part1) (S.fromList part1)

reachable bs s q
    | S.size q == 0 = s
    | otherwise = reachable bs (S.union s unknowns) (S.union (S.drop 1 q) unknowns)
    where n = S.elemAt 0 q
          nexts = map (\b -> safeeval n b) bs
          unknowns = S.fromList $ filter (\v -> S.notMember v s) nexts
          safeeval n b
            | next > 9999 = n
            | otherwise = next
            where next = eval n b

eval num (Push p) = (num * 10) + p
eval num (Mult f) = num * f
eval num (Div d) = div num d
eval num (Swap from to) = read $ concatMap translate $ show num
    where translate c
            | elem c (show from) = show to
            | otherwise = [c]
eval num Octal = read $ printf "%o" num
eval num Backspace
    | num < 10 = 0
    | otherwise = div num 10

parse str = map decode buttons
    where buttons = words $ filter (\c -> not (elem c "[]")) str
          decode ('*':ns) = Mult $ read ns
          decode ('/':ns) = Div $ read ns
          decode "oct" = Octal
          decode "bksp" = Backspace
          decode s
            | length cs == 1 = Push $ read $ head cs
            | otherwise = Swap (read (cs !! 0)) (read (cs !! 2))
            where cs = groupBy digits s
                  digits a b = isDigit a == isDigit b

main :: IO ()
main = interact (unlines . process . concatMap parse . lines)
