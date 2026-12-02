import Data.Map (Map)
import qualified Data.Map as Map
import Data.List (sort, sortOn, foldl')
import Data.Ord (Down(Down))

-- day 1

day1_1 = do
    input <- readFile "input/day1.txt"
    let ids :: [Int] = map read . lines $ input
    let freqs = Map.fromListWith (+) (map (,1) ids)
    let most_common = map fst. take 3 . sortOn (Down . snd) . Map.toList $ freqs
    let answer = product most_common
    print answer

day1_2 = do
    input <- readFile "input/day1.txt"
    let ids :: [Int] = map read . lines $ input
    let freqs = Map.fromListWith (+) (map (,1) ids)
    let most_common = map fst. take 3 . sortOn snd . Map.toList $ freqs
    let answer = product most_common
    print answer

-- day 2

data Colour = R|O|Y|G|B|V
    deriving (Show,Eq,Ord,Enum,Bounded)

colour :: Char -> Colour
colour 'r' = R
colour 'o' = O
colour 'y' = Y
colour 'g' = G
colour 'b' = B
colour 'v' = V

day2_1 = do
    input <- readFile "input/day2.txt"
    let colours = map colour input
        move1 (current_colour, past_moves) to_colour =
            let mx = fromEnum (maxBound :: Colour) + 1
                moves = (fromEnum to_colour - fromEnum current_colour - 1 + mx) `mod` mx + 1
            in (to_colour, past_moves + moves)
        simulate = snd $ foldl' move1 (R,0) colours
    print simulate

day2_2 = do
    input <- readFile "input/day2.txt"
    let answer = length input * 6 - 5
    print answer
