import AoC
import Data.List
import Data.List.Split
import Data.Maybe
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
parse = map (parseStringToButton) . words . filter (\c -> c /= '[' && c /= ']')

convert :: String -> String -> String -> String
convert "" _ _ = ""
convert (c : cs) a b
  | c == head a = b ++ (convert cs a b)
  | otherwise = c : (convert cs a b)

decimalToOctal :: Int -> String
decimalToOctal 0 = "0"
decimalToOctal n = decimalToOctalHelper n []

decimalToOctalHelper :: Int -> String -> String
decimalToOctalHelper 0 acc = acc
decimalToOctalHelper n acc = decimalToOctalHelper (n `div` 8) (show (n `mod` 8) ++ acc)

operation :: Int -> Button -> Int
operation number (Number n) = read $ (show number) ++ (show n)
operation number (Multiplication n) = number * n
operation number (Division n) = number `div` n
operation number (Convert a b) = read $ convert (show number) (show a) (show b)
operation number Oct = readInt $ decimalToOctal number
operation number Bksp
  | number < 10 = 0
  | otherwise = read $ init $ show number

safeOperation :: Int -> Button -> Int
safeOperation n b
  | result > 9999 = n
  | otherwise = result
  where
    result = operation n b

calculate :: Int -> [Int] -> [Button] -> [Int]
calculate 0 values _ = values
calculate steps values buttons = calculate (steps - 1) (nub [safeOperation n b | n <- values, b <- buttons]) buttons

calculateDistinct :: [Int] -> [Int] -> [Button] -> [Int]
calculateDistinct visited [] _ = visited
calculateDistinct visited values buttons = calculateDistinct (nub (visited ++ distinct)) distinct buttons
  where
    distinct = [safeOperation n b | n <- values, b <- buttons, not (elem (safeOperation n b) visited)]

part1 :: [Button] -> Int
part1 = sum . calculate 3 [0]

part2 :: [Button] -> Int
part2 = sum . calculateDistinct [] [0]

main :: IO ()
main = runDay parse part1 part2
