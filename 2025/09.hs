import Data.Char
import Data.List

pairings (a:[]) = []
pairings (a:bs) = [ sort [a,b] | b <- bs] ++ pairings bs

area ps = range xs * range ys
    where (xs,ys) = unzip ps
          range rs = 1 + maximum rs - minimum rs

green xl yl [(ax,ay),(bx,by)]
    | any (\(_,ys) -> (minimum ys) <= floor && (maximum ys) > floor) xcross = False
    | any (\(_,ys) -> (minimum ys) < roof && (maximum ys) >= roof) xcross = False
    | any (\(_,xs) -> (minimum xs) <= lwall && (maximum xs) > lwall) ycross = False
    | any (\(_,xs) -> (minimum xs) < rwall && (maximum xs) >= rwall) ycross = False
    | otherwise = True
    where [floor,roof] = sort [ay,by]
          [lwall,rwall] = sort [ax,bx]
          xcross = filter (\(x, _) -> x > lwall && x < rwall) xl
          ycross = filter (\(y, _) -> y > floor && y < roof) yl

line (xl,yl) [a] = (xl,yl)
line (xl,yl) ((ax,ay):(bx,by):cs)
    | ax == bx = line ((ax, sort [ay,by]):xl, yl) ((bx,by):cs)
    | ay == by = line (xl, (ay, sort [ax,bx]):yl) ((bx,by):cs)

process :: [(Int,Int)] -> [String]
process ps = map (show.maximum.map area) [allpairs,greenpairs]
    where allpairs = pairings ps
          (xlines,ylines) = line ([],[]) $ ps ++ take 1 ps
          greenpairs = filter (green xlines ylines) allpairs

parse s = read $ "(" ++ s ++ ")"

main :: IO ()
main = interact (unlines . process . map parse . lines)
