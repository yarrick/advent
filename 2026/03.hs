import qualified Data.Map as M

process ((rows,cols),m) = map (show.length.filter (corners m)) [rects, concatMap tilt rects]
    where rect (r,c) = zip (repeat (r,c)) $ zip (repeat 0) [1..size]
            where size = maximum [cols - c, rows - r]
          rects = concatMap rect $ M.keys m
          tilt (p,(dr,dc)) = (p,(dr,dc)) : zip (repeat p) ts
            where ts = map (\d -> (dc-d,d)) [1..dc - 1]

corners m ((r,c),(dr,dc)) = all (\p -> M.member p m) cs
    where cs = [(r,c), (r+dr,c+dc), (r+dc,c-dr), (r+dr+dc,c-dr+dc)]

parse ls = (size, M.fromList $ filter (\(p,v) -> v == '#') cells)
    where cols = zip [0..] $ map (zip [0..]) ls
          cells = concatMap (\(r,cs) -> [ ((r,c),v) | (c,v) <- cs ]) cols
          size = fst $ last cells

main :: IO ()
main = interact (unlines . process . parse . lines)
