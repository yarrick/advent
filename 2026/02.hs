import Data.List

process :: [String] -> [String]
process rows = map (show.fst) [dist, longer (start) $ group $ sort instr]
    where start = (0, cycle "roygbv")
          instr = concat $ take 1 rows
          dist = foldl follow start instr

follow :: (Int,String) -> Char -> (Int,String)
follow (len,road) w = (len + 1 + length (jumped), next)
    where (jumped,next) = break (w==) $ tail road

longer (len,road) instr
    | length goodinstr == 0 = (len,road)
    | otherwise = longer res $ map usedinstr goodinstr
    where goodinstr = filter (\i -> length i > 0) instr
          followed = map (\c -> (c, follow (len,road) c)) $ concatMap (take 1) goodinstr
          (used, res) = head $ reverse $ sortOn snd followed
          usedinstr i
            | i == [] = []
            | head i == used = tail i
            | otherwise = i

main :: IO ()
main = interact (unlines . process . lines)
