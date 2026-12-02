import Data.List

process (instr:is) = map (show.fst) [dist, longer (start) $ group $ sort instr]
    where start = (0, cycle "roygbv")
          dist = foldl follow start instr

follow :: (Int,String) -> Char -> (Int,String)
follow (len,road) w = (len + 1 + length (jumped), next)
    where (jumped,next) = break (w==) $ tail road

longer r [] = r
longer (len,road) instr = longer (foldl follow (len,road) chosen) rest
    where followed = map (\c -> (c, follow (len,road) c)) $ concatMap (take 1) instr
          (used, res) = head $ reverse $ sortOn snd followed
          ([chosen],rest) = partition (\c -> elem used c) instr

main :: IO ()
main = interact (unlines . process . lines)
