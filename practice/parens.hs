import Data.List (elemIndex)

step :: Char -> Int
step '(' = 1
step ')' = -1
step _ = 0

minus_one_finder :: [Char] -> Int
minus_one_finder content = case elemIndex (-1) . scanl (+) 0 . map step $ content of
    Just num -> num
    Nothing -> -1

main :: IO()
main = do
    content <- readFile "input/practice-parens.txt"
    putStrLn $ "Part 1: " ++ show ( sum $ map step content )
    putStrLn $ "Part 2: " ++ show ( minus_one_finder content )

