import AoC
import Data.List (sortBy)

colors :: [Char]
colors = ['r', 'o', 'y', 'g', 'b', 'v']

colorsSorted :: [Char]
colorsSorted = ['r', 'v', 'b', 'g', 'y', 'o']

indexOf :: Char -> [Char] -> Int
indexOf _ [] = -1
indexOf f (c : cs)
  | c == f = 0
  | otherwise = 1 + indexOf f cs

parse :: String -> [Char]
parse string = string

distance :: Char -> Char -> Int
distance next position
  | indexOf next colors > indexOf position colors = indexOf next colors - indexOf position colors
  | otherwise = length colors + (indexOf next colors - indexOf position colors)

part1 :: [Char] -> Int
part1 = fst . foldl' (\(count, position) c -> (count + distance c position, c)) (0, 'r')

sort :: [Char] -> [Char]
sort = sortBy (\a b -> compare (indexOf a colorsSorted) (indexOf b colorsSorted))

part2 :: [Char] -> Int
part2 = part1 . sort

main :: IO ()
main = runDay parse part1 part2