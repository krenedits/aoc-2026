import AoC
import Control.Monad (foldM)
import Data.List
import Data.List.Split
import Data.Maybe

type Barcode = String

type Barcodes = [Barcode]

parse :: String -> Barcodes
parse = lines

compatible :: Char -> Char -> Bool
compatible a b = a == b || a == '?' || b == '?'

isPrefix :: Barcode -> Barcode -> Bool
isPrefix a = and . zipWith compatible a

merge :: Barcode -> Barcode -> Barcode
merge b1 "" = b1
merge "" b2 = b2
merge (b1 : b1s) (b2 : b2s)
  | b1 == '?' = b2 : merge b1s b2s
  | otherwise = b1 : merge b1s b2s

unify :: Barcode -> Barcode -> Maybe Barcode
unify b1 b2
  | isPrefix b1 b2 = Just (merge b1 b2)
  | otherwise = Nothing

matches :: Barcodes -> Bool
matches [] = True
matches (b : bs) = isJust $ foldM unify b bs

matchesInit :: Int -> Barcode -> Bool
matchesInit len b = matches $ chunksOf len b

solution :: Barcode -> Int
solution barcode = fromMaybe len (find (`matchesInit` barcode) [1 .. len])
  where
    len = length barcode

part1 :: Barcodes -> Int
part1 = sum . map solution

part2 :: Barcodes -> Int
part2 = solution . concat

main :: IO ()
main = runDay parse part1 part2