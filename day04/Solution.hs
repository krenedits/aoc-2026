import AoC

type Barcode = String

type Barcodes = [Barcode]

parse :: String -> Barcodes
parse = lines

isPrefix :: Barcode -> Barcode -> Bool
isPrefix "" "" = True
isPrefix "" _ = True
isPrefix _ "" = False
isPrefix (a : as) (b : bs)
  | a == b || a == '?' || b == '?' = isPrefix as bs
  | otherwise = False

merge :: Barcode -> Barcode -> Barcode
merge b1 "" = b1
merge "" b2 = b2
merge (b1 : b1s) (b2 : b2s)
  | b1 == '?' = b2 : merge b1s b2s
  | otherwise = b1 : merge b1s b2s

isSame :: Barcode -> Barcode -> (Barcode, Bool)
isSame b1 b2 = (merge b1 b2, isPrefix b1 b2)

matches :: String -> Int -> Barcode -> Bool
matches _ _ "" = True
matches toFind len b
  | snd same = matches (fst same) len (drop len b)
  | otherwise = False
  where
    same = isSame (take len b) toFind

matchesInit :: Int -> Barcode -> Bool
matchesInit len b = matches (take len b) len b

count :: Barcode -> Int -> Int
count b len
  | len >= length b = len
  | matchesInit len b = len
  | otherwise = count b (len + 1)

part1 :: Barcodes -> Int
part1 [] = 0
part1 (b : bs) = count b 1 + part1 bs

part2 :: Barcodes -> Int
part2 bs = count (concat bs) 1

main :: IO ()
main = runDay parse part1 part2
