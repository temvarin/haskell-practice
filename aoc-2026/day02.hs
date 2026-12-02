import Data.Ord (Down(Down))
import Data.List (sortOn)
waypoints :: Char -> Int
waypoints 'r' = 6
waypoints 'o' = 1
waypoints 'y' = 2
waypoints 'g' = 3
waypoints 'b' = 4
waypoints 'v' = 5
waypoints w = error ("Unknown waypoint: " ++ [w])

distance :: Int -> Int -> Int
distance from to 
    | to `mod` 6 /= from `mod` 6 = (to - from) `mod` 6
    | otherwise = 6

step :: (Int, Int) -> Char -> (Int, Int)
step (position, total) waypoint = (target, total + distance position target)
    where
        target = waypoints waypoint

travel :: String -> Int
travel path = snd ( foldl' step (0, 0) path)

main :: IO()
main = do
    contents <- readFile "input/day02.txt"
    putStrLn ( "Part 1: " ++ show ( travel contents ))
    putStrLn ( "Part 2: " ++ show ( travel (sortOn (Down . waypoints) contents )))