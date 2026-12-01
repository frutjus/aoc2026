import Data.Map (Map)
import qualified Data.Map as Map
import Data.List (sort, sortOn)
import Data.Ord (Down(Down))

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
