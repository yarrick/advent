import Data.List

process :: [Int] -> [String]
process ids = map (show.product.map head.take 3)[reverse nums, nums]
    where nums = sortBy (\a b -> compare (length a) (length b)) $ group $ sort ids

main :: IO ()
main = interact (unlines . process . map read . lines)
