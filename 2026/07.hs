import qualified Data.Map as M

data Location = Known (Int,Int) | Offset (Int,Int) String | Between String String deriving (Show, Eq)

process instrs = map show [m M.! "SHOVEL"]
    where known (n, Known p) = [(n,p)]
          known _ = []
          m = deduce (M.fromList $ concatMap known instrs) [] instrs

deduce m [] [] = m
deduce m ds []
    | M.member "SHOVEL" m = m
    | otherwise = deduce m [] ds
deduce m ds ((n,Known _):is) = deduce m ds is
deduce m ds ((n,Offset (dx,dy) ref):is)
    | M.notMember ref m = deduce m ((n,Offset (dx,dy) ref):ds) is
    | otherwise = deduce (M.insert n (rx+dx,ry+dy) m) ds is
        where (rx,ry) = m M.! ref
deduce m ds ((n,Between aref bref):is)
    | M.notMember aref m || M.notMember bref m = deduce m ((n,Between aref bref):ds) is
    | otherwise = deduce (M.insert n (div (ax+bx) 2, div (ay+by) 2) m) ds is
        where [(ax,ay), (bx,by)] = map (m M.!) [aref, bref]

parse :: String -> (String, Location)
parse str
    | (ws !! 0) == "at" = (name, Known $ coords (ws !! 1))
    | length ws > 2 && (ws !! 1) == "from" = (name, Offset (coords (ws !! 0)) (ws !! 2))
    | otherwise = (name, Between (ws !! 1) (ws !! 3))
    where (name:is:ws) = words str
          coords s = read $ filter ('+'/=) $ "(" ++ s ++ ")"

main :: IO ()
main = interact (unlines . process . map parse . lines)
