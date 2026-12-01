import AoC
import Data.List
import Data.Map.Strict qualified as M
import Data.Ord

parse :: String -> [Int]
parse = map read . lines

occurences :: [Int] -> [(Int, Int)]
occurences ids = M.toList $ M.fromListWith (+) [(x, 1) | x <- ids]

part1 :: [Int] -> Int
part1 ids = product (map fst (take 3 (sortOn (Down . snd) (occurences ids))))

part2 :: [Int] -> Int
part2 ids = product (map fst (take 3 (sortOn snd (occurences ids))))

main :: IO ()
main = runDay parse part1 part2