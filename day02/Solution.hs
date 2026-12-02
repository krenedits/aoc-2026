import AoC
import Data.List (sortOn)

colors :: [Char]
colors = "roygbv"

colorsSorted :: [Char]
colorsSorted = "rvbgyo"

indexOf :: Char -> [Char] -> Int
indexOf _ [] = -1
indexOf f (c : cs)
  | c == f = 0
  | otherwise = 1 + indexOf f cs

parse :: String -> [Char]
parse = filter (`elem` colors)

distance :: Char -> Char -> Int
distance next position
  | nextIndex > positionIndex = diff
  | otherwise = length colors + diff
  where
    diff = nextIndex - positionIndex
    nextIndex = indexOf next colors
    positionIndex = indexOf position colors

part1 :: [Char] -> Int
part1 = fst . foldl' (\(count, position) c -> (count + distance c position, c)) (0, 'r')

sort :: [Char] -> [Char]
sort = sortOn (`indexOf` colorsSorted)

part2 :: [Char] -> Int
part2 = part1 . sort

main :: IO ()
main = runDay parse part1 part2