process (seed,start,len) = [take len $ drop (start-1) $ extend seed (start+len) 1]

extend str goal i
    | length str > goal = str
    | otherwise = extend (str ++ ns) goal (succ i)
        where ns = reverse $ take i $ drop (i-1) str

parse :: [String] -> (String, Int, Int)
parse setup = (seed, read start, read len)
    where [seed,start,len] = map (last.words) setup

main :: IO ()
main = interact (unlines . process . parse . lines)
