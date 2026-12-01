import AoC
import Data.List
import Data.Map.Strict qualified as M
import Data.Ord

parse :: String -> [Int]
parse = map read . lines

occurences :: [Int] -> [(Int, Int)]
occurences ids = M.toList $ M.fromListWith (+) [(x, 1) | x <- ids]

solution :: (Ord b) => ((Int, Int) -> b) -> [Int] -> Int
solution order = product . map fst . take 3 . sortOn order . occurences

part1 :: [Int] -> Int
part1 = solution $ Down . snd

part2 :: [Int] -> Int
part2 = solution snd

main :: IO ()
main = runDay parse part1 part2