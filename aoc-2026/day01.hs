import Data.List (group, sortOn, sort)
import Data.Ord (Down(Down))

productOfTop3 :: Ord a => ([Int] -> a) -> [Int] -> Int
productOfTop3 key = product . map head . take 3 . sortOn key . group . sort

partOne, partTwo :: [Int] -> Int
partOne = productOfTop3 ( Down . length)
partTwo = productOfTop3 length

main :: IO()
main = do
    contents <- map ( read :: String -> Int ) . lines <$> readFile "input/day01.txt"
    print (partOne contents)
    print (partTwo contents)
    