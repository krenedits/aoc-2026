import AoC
import Data.Map.Strict qualified as M

type Position = (Int, Int)

type Grid = M.Map Position Char

tree :: Char
tree = '#'

parse :: String -> Grid
parse text = M.fromList [((i, j), c) | (i, str) <- zip [0 ..] (lines text), (j, c) <- zip [0 ..] str]

treePositions :: Grid -> [Position]
treePositions = M.keys . M.filter (== tree)

getDistance :: Position -> Position -> Int
getDistance (px, py) (pindex, pjndex) = (pindex - px) ^ 2 + (pjndex - py) ^ 2

diagonallyConnectable :: Position -> Position -> [Position] -> Bool
diagonallyConnectable p1 p2 ps = length (filter (\p3 -> getDistance p1 p3 == distance && getDistance p2 p3 == 2 * distance || getDistance p2 p3 == distance && getDistance p1 p3 == 2 * distance) ps) == 2
  where
    distance = getDistance p1 p2

connectable :: Position -> Position -> [Position] -> Bool
connectable (px, py) (pindex, pjndex) ps = px == pindex && elem (px + distance, py) ps && elem (px + distance, pjndex) ps
  where
    distance = pjndex - py

isTopLeftCorner :: Position -> [Position] -> Int
isTopLeftCorner _ [] = 0
isTopLeftCorner p ps = length $ filter (\px -> connectable p px ps) ps

solution1 :: [Position] -> Int
solution1 [] = 0
solution1 (p : ps) = isTopLeftCorner p ps + solution1 ps

part1 :: Grid -> Int
part1 = solution1 . treePositions

isTopVertexHelper :: Position -> [Position] -> [Position]
isTopVertexHelper _ [] = []
isTopVertexHelper p (px : ps)
  | diagonallyConnectable p px ps = px : isTopVertexHelper p ps
  | otherwise = isTopVertexHelper p ps

isTopVertex :: Position -> [Position] -> Int
isTopVertex _ [] = 0
isTopVertex p ps = length $ isTopVertexHelper p ps

solution2 :: [Position] -> Int
solution2 [] = 0
solution2 (p : ps) = isTopVertex p ps + solution2 ps

part2 :: Grid -> Int
part2 = solution2 . treePositions

main :: IO ()
main = runDay parse part1 part2
