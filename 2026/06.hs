import Data.List
import qualified Data.Map as M

process joins = [show $ fst $ head $ peel conns, show (solve cm (map (distmap cm) [1..3]) [1..3] $ knowns conns)]
    where conns = map (\vs -> (fst (head vs), map snd vs)) $ groupBy fsts $ sort $ pairs joins
          cm = M.fromList conns
          fsts a b = fst a == fst b

solve cm ps fp (target, fixed)
    | length goal == 1 = head goal
    | otherwise = solve cm (ps++[distmap cm new]) (fp++[new]) (target, fixed ++ npos)
    where pos n = (n, foldl1 intersect $ map cands $ zip fixed $ map (\m -> m M.! n) ps)
          (_,goal) = pos target
          answers = map pos $ M.keys $ head ps
          known = filter (\(_,a) -> length a == 1) answers
          (new,npos) = head $ filter (\(p,_) -> not $ elem p fp) known

cands ((x, y), dist) = [(xp,yp) | xp <- [x-dist..x+dist], yp <- [y-dist..y+dist],
                                  abs (x - xp) + abs (y - yp) == dist]

knowns cs
    | maximum (map fst cs) < 10 = (7, [(11, 20), (10, 22), (12, 20)])
    | otherwise = (2026, [(47, 30), (29, 59), (56, 35)])

distmap cm val = locate cm (M.fromList [(val,0)]) [(val,0)]
    where locate m dm [] = dm
          locate m dm ((n,dist):ns) = locate m nextdm (nub $ ns ++ vals)
              where nbrs = filter (\p -> M.notMember p dm) $ m M.! n
                    vals = zip nbrs (repeat (succ dist))
                    nextdm = M.fromList $ M.toList dm ++ vals

peel ps
    | length ps == 1 = ps
    | otherwise = peel $ concatMap update ps
    where edge = map fst $ filter (\(k,v) -> length v <= 3) ps
          update (k,vs)
            | elem k edge = []
            | otherwise = [(k, filter (\v -> not $ elem v edge) vs)]

pairs [] = []
pairs ((k,ts):ns) = zip (repeat k) ts ++ [ (t,k) | t <- ts] ++ pairs ns

parse :: String -> (Int, [Int])
parse str = (read num, read $ '[' : tail end ++ "]")
    where (num,end) = break ('-'==) str

main :: IO ()
main = interact (unlines . process . map parse . lines)
