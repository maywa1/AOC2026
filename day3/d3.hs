import qualified Data.Set as Set

trees :: [String] -> Set.Set (Int, Int)
trees grid =
  Set.fromList
    [ (row, col)
    | (row, line) <- zip [0 ..] grid
    , (col, '#') <- zip [0 ..] line
    ]

part1 :: [String] -> Int
part1 grid =
  length
    [ ()
    | (row, col) <- Set.toList $ trees grid
    , side <- [1 .. length grid - 1 - row]
    , all
        (`Set.member` trees grid)
        [ (row, col + side)
        , (row + side, col)
        , (row + side, col + side)
        ]
    ]

part2 :: [String] -> Int
part2 grid =
  length
    [ ()
    | (row, col) <- Set.toList $ trees grid
    , side <- [1 .. length grid - 1 - row]
    , inclination <- [0 .. length grid - 1 - row - side]
    , all
        (`Set.member` trees grid)
        [ (row + side, col - inclination)
        , (row + inclination, col + side)
        , (row + side + inclination, col + side - inclination)
        ]
    ]

getContent :: IO [String]
getContent = do
  content <- readFile "i3.txt"
  return $ lines content
