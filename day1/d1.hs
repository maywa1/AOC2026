import Data.List (group, sort, sortOn)

part1 :: [String] -> String
part1 input =
  show
    $ product
    $ map (read . fst)
    $ take 3
    $ reverse
    $ sortOn snd
    $ map (\xs -> (head xs, length xs))
    $ group (sort input)

part2 :: [String] -> String
part2 input =
  show
    $ product
    $ map (read . fst)
    $ take 3
    $ sortOn snd
    $ map (\xs -> (head xs, length xs))
    $ group (sort input)
