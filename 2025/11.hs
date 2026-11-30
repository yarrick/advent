import qualified Data.Map as M
import qualified Data.Set as S
import Data.List

reachable :: (String, [String]) -> M.Map String (S.Set String) -> M.Map String (S.Set String)
reachable (n, tgts) r = foldr ins r adds
    where adds = zip tgts $ cycle [S.singleton n]
          ins (k,s) m
            | M.member k m = M.insert k (S.union (m M.! k) s) m
            | otherwise = M.insert k s m

paths :: M.Map String (S.Set String) -> M.Map String [String] -> M.Map String Int -> [String] -> M.Map String Int
paths _ _ pm [] = pm
paths rt tree pm (n:ns)
    | M.notMember n rt = paths rt tree (update n pm) ns
    | otherwise = paths rt tree (update n pm) $ nub (ns ++ sources)
    where sources = S.toList $ rt M.! n
          score = sum $ map (\v -> pm M.! v) $ tree M.! n
          update r m = M.insert r score m

pathcount rtree tree start end
    | M.notMember end rtree = 0
    | M.notMember start pmap = 0
    | otherwise = pmap M.! start
    where pmap = paths rtree (M.insert end [] tree) startpaths (S.toList $ rtree M.! end)
          startpaths = M.insert end 1 $ M.fromList $ zip (M.keys tree) (repeat 0)

process pos = map show [pathcount rtree tree "you" "out",
                        (minimum [pathcount rtree tree "svr" "dac", pathcount rtree tree "svr" "fft"]) *
                        (maximum [pathcount rtree tree "dac" "fft", pathcount rtree tree "fft" "dac"]) *
                        (minimum [pathcount rtree tree "dac" "out", pathcount rtree tree "fft" "out"])]
    where rtree = foldr reachable M.empty pos
          tree = M.insert "out" [] $ M.fromList pos

parse s = (filter (':'/=) dev, outs)
    where (dev:outs) = words s

main :: IO ()
main = interact (unlines . process . map parse . lines)
