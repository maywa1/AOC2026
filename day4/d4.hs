part1 :: [String] -> Int
part1 input = sum $ map findMinPattern input

part2 :: [String] -> Int
part2 input = findMinPattern $ concat input

findMinPattern :: String -> Int
findMinPattern barcode = go 1
 where
  go :: Int -> Int
  go len =
    if isPattern barcode len
      then len
      else go (len + 1)

isPattern :: String -> Int -> Bool
isPattern barcode len = go barcode (replicate len '?') ""
 where
  go :: String -> String -> String -> Bool
  go "" _ _ = True
  go xs "" seen = go xs (reverse seen) ""
  go (x : xs) (y : ys) seen
    | x == '?' = go xs ys (y : seen)
    | y == '?' || x == y = go xs ys (x : seen)
    | otherwise = False
