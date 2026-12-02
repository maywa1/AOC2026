import Data.List (group, sort, sortOn)

solution :: [String] -> String
solution input =
  show
    $ product
    $ map (read . fst)
    $ take 3
    $ reverse
    $ sortOn snd
    $ map (\xs -> (head xs, length xs))
    $ group (sort input)

main :: IO ()
main = do
  content <- readFile "inputd1.txt"
  putStrLn $ solution (lines content)
