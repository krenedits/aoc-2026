import AoC
import Data.Map.Strict qualified as M
import Data.Set qualified as S

type Position = (Int, Int)

type Trees = S.Set Position

type Grid = M.Map Position Char

tree :: Char
tree = '#'

parse :: String -> Grid
parse text = M.fromList [((i, j), c) | (i, str) <- zip [0 ..] (lines text), (j, c) <- zip [0 ..] str]

treePositions :: Grid -> Trees
treePositions = M.keysSet . M.filter (== tree)

getVector :: Position -> Position -> Position
getVector (px, py) (pindex, pjndex) = (-(pjndex - py), pindex - px)

connectable :: Bool -> Position -> Position -> Trees -> Bool
connectable first (px, py) (pindex, pjndex) ps = (not first || v2 == 0) && S.member (px + v1, py + v2) ps && S.member (pindex + v1, pjndex + v2) ps
  where
    (v1, v2) = getVector (px, py) (pindex, pjndex)

solution :: Bool -> Trees -> Int
solution sameRow ps = sum [1 | p1 <- list, p2 <- list, p1 /= p2, connectable sameRow p1 p2 ps]
  where
    list = S.toList ps

part1 :: Grid -> Int
part1 = (`div` 2) . solution True . treePositions

part2 :: Grid -> Int
part2 = (`div` 4) . solution False . treePositions

main :: IO ()
main = runDay parse part1 part2
