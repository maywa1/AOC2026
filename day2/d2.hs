import Data.List (sortOn)

roygbv = "roygbv"
pattern = tail $ cycle roygbv

part1 :: String -> Int
part1 = go pattern
 where
  go :: String -> String -> Int
  go _ [] = 0
  go (x : xs) program@(y : ys)
    | x == y = 1 + go xs ys
    | otherwise = 1 + go xs program

part2 :: String -> Int
part2 input = part1 $ sortedInput input
 where
  sortedInput :: String -> String
  sortedInput = reverse . sortOn lookupWeight
  lookupWeight c = lookup c weight

  weight = ('r', length roygbv) : tail (zip roygbv [0 .. length roygbv - 1])
