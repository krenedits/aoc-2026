import AoC
import Data.List.Split
import Data.Maybe
import Data.Set qualified as S
import Numeric (showOct)
import Text.Read (readMaybe)

data Button = Number Int | Multiplication Int | Division Int | Convert Int Int | Oct | Bksp
  deriving (Show)

readInt :: String -> Int
readInt s = fromMaybe (error ("nem szám: " ++ s)) (readMaybe s)

parseStringToButton :: String -> Button
parseStringToButton "oct" = Oct
parseStringToButton "bksp" = Bksp
parseStringToButton ('*' : n) = Multiplication (readInt n)
parseStringToButton ('/' : n) = Division (readInt n)
parseStringToButton s = case splitOn "->" s of
  [n1] -> Number (readInt n1)
  [n1, n2] -> Convert (readInt n1) (readInt n2)
  _ -> error ("hibás bemenet: " ++ s)

parse :: String -> [Button]
parse = map parseStringToButton . words . filter (\c -> c /= '[' && c /= ']')

convert :: String -> String -> String -> String
convert "" _ _ = ""
convert (c : cs) a b
  | c == head a = b ++ convert cs a b
  | otherwise = c : convert cs a b

operation :: Int -> Button -> Int
operation number (Number n) = readInt $ show number ++ show n
operation number (Multiplication n) = number * n
operation number (Division n) = number `div` n
operation number (Convert a b) = readInt $ convert (show number) (show a) (show b)
operation number Oct = readInt $ showOct number ""
operation number Bksp = number `div` 10

safeOperation :: Int -> Button -> Int
safeOperation n b
  | result > 9999 = n
  | otherwise = result
  where
    result = operation n b

step :: [Button] -> S.Set Int -> S.Set Int
step buttons values = S.fromList [safeOperation n b | n <- S.toList values, b <- buttons]

calculate :: [Button] -> S.Set Int
calculate buttons = iterate (step buttons) (S.fromList [0]) !! 3

calculateDistinct :: [Button] -> [Int]
calculateDistinct buttons = go S.empty (S.singleton 0)
  where
    go visited values
      | S.null values = S.toList visited
      | otherwise = go (S.union visited distinct) distinct
      where
        distinct = S.difference (step buttons values) visited

part1 :: [Button] -> Int
part1 = sum . calculate

part2 :: [Button] -> Int
part2 = sum . calculateDistinct

main :: IO ()
main = runDay parse part1 part2
