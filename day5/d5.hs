import Control.Monad (replicateM)
import Data.List (
  isInfixOf,
  isPrefixOf,
  nub,
  subsequences,
 )
import qualified Data.Set as Set

data Instruction
  = Append String
  | MultiplyBy Int
  | DivideBy Int
  | Replace String String
  | Oct
  | Backspace
  deriving (Show, Eq)

possible3Instructions :: [Instruction] -> [[Instruction]]
possible3Instructions instructions =
  concatMap (`replicateM` instructions) [0 .. 3]

run :: Int -> [Instruction] -> Int
run display instructions = foldl applyInstruction display instructions
 where
  applyInstruction :: Int -> Instruction -> Int
  applyInstruction display instruction =
    case instruction of
      Append n ->
        if display == 0 then read n else read $ show display ++ n
      MultiplyBy n ->
        display * n
      DivideBy n ->
        display `div` n
      Replace x y ->
        read $ replace x y $ show display
      Oct ->
        read $ decimalToOctal display
      Backspace ->
        if display < 10 then 0 else read $ init $ show display

decimalToOctal :: Int -> String
decimalToOctal 0 = "0"
decimalToOctal x = decimalToOctal (x `div` 8) ++ show (x `mod` 8)

replace :: String -> String -> String -> String
replace x y [] = []
replace x y s
  | x `isPrefixOf` s = y ++ replace x y (drop (length x) s)
  | otherwise = head s : replace x y (tail s)

parse :: String -> [Instruction]
parse input = go $ words $ filter (`notElem` "[]") input
 where
  go :: [String] -> [Instruction]
  go instructions = map parseInstruction instructions

  parseInstruction :: String -> Instruction
  parseInstruction ('*' : xs) = MultiplyBy $ read xs
  parseInstruction ('/' : xs) = DivideBy $ read xs
  parseInstruction instruction =
    case instruction of
      _
        | "->" `isInfixOf` instruction ->
            let (x, _ : _ : y) = break (== '-') instruction
             in Replace x y
      "oct" -> Oct
      "bksp" -> Backspace
      n -> Append n

part1 :: String -> Int
part1 input =
  sum $ nub $ map (run 0) $ possible3Instructions (parse input)

limitedPress :: Int -> Instruction -> Int
limitedPress display instruction
  | result > 9999 = display
  | otherwise = result
 where
  result = run display [instruction]

reachable :: [Instruction] -> Set.Set Int
reachable instructions = go Set.empty [0]
 where
  go seen [] = seen
  go seen (n : queue)
    | n `Set.member` seen = go seen queue
    | otherwise =
        go (Set.insert n seen) (map (limitedPress n) instructions ++ queue)

part2 :: String -> Int
part2 = sum . Set.toList . reachable . parse
