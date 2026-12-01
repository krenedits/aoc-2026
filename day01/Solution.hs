import AoC
import Data.List

parse :: String -> [Int]
parse text = map (\i -> read i :: Int) (lines text)

increment :: Int -> [(Int, Int)] -> [(Int, Int)]
increment _ [] = []
increment idToFind ((id1, count) : counts)
  | idToFind == id1 = (id1, count + 1) : (increment idToFind counts)
  | otherwise = (id1, count) : (increment idToFind counts)

unique :: (Eq a) => [a] -> [a]
unique [] = []
unique (x : xs)
  | elem x xs = unique xs
  | otherwise = x : (unique xs)

occurences :: [Int] -> [(Int, Int)]
occurences ids = foldl (\acc i -> increment i acc) (map (\i -> (i, 0)) (unique ids)) ids

part1 :: [Int] -> Int
part1 ids = foldl (\acc (i, _) -> acc * i) 1 (take 3 (sortBy (\(_, ac) (_, bc) -> compare bc ac) (occurences ids)))

part2 :: [Int] -> Int
part2 ids = foldl (\acc (i, _) -> acc * i) 1 (take 3 (sortBy (\(_, ac) (_, bc) -> compare ac bc) (occurences ids)))

day1 :: (String -> [Int]) -> ([Int] -> Int) -> ([Int] -> Int) -> IO ()
day1 p p1 p2 = runDay p p1 p2

main :: IO ()
main = day1 parse part1 part2