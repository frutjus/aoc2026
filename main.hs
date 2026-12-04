import Data.Map (Map)
import qualified Data.Map as Map
import Data.Array (Array)
import qualified Data.Array as Arr
import Data.List (sort, sortOn, foldl')
import Data.Ord (Down(Down))
import Data.Maybe (fromMaybe)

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

-- day 3

day3_1 = do
    input <- readFile "input/day3.txt"
    let coord_pairs = [((r,c),v) | (r,col) <- zip [0..] (lines input), (c,v) <- zip [0..] col]
        mx = subtract 1 . length . head . lines $ input 
        forest = Arr.array ((0,0),(mx,mx)) coord_pairs
        answer = [(topleft, topright, bottomleft, bottomright)
            | r <- [0..mx-1], c <- [0..mx-1]
            , let topleft = (r,c)
            , forest Arr.! topleft == '#'
            , d <- [1..mx-c]
            , let topright = (r,c+d)
            , forest Arr.! topright == '#'
            , let bottomleft = (r+d, c)
            , fst bottomleft <= mx
            , forest Arr.! bottomleft == '#'
            , let bottomright = (r+d, c+d)
            , forest Arr.! bottomright == '#'
            ]
    mapM_ print answer
    print (length answer)

day3_2 = do
    input <- readFile "input/day3.txt"
    let coord_pairs = [((r,c),v) | (r,col) <- zip [0..] (lines input), (c,v) <- zip [0..] col]
        mx = subtract 1 . length . head . lines $ input 
        forest = Arr.array ((0,0),(mx,mx)) coord_pairs
        answer = [(topleft, topright, bottomleft, bottomright)
            | r <- [0..mx-1], c <- [0..mx-1]
            , let topleft = (r,c)
            , forest Arr.! topleft == '#'
            , dr <- [0..mx-r], dc <- [1..mx-c]
            , let topright = (r+dr,c+dc)
            , forest Arr.! topright == '#'
            , let bottomleft = (r+dc, c-dr)
            , fst bottomleft <= mx, snd bottomleft >= 0
            , forest Arr.! bottomleft == '#'
            , let bottomright = (r+dr+dc, c+dc-dr)
            , fst bottomright <= mx
            , forest Arr.! bottomright == '#'
            ]
    --mapM_ print answer
    print (length answer)

day4_1 = do
    input <- readFile "input/day4.txt"
    let solve1 barcode =
            let tries = [1..length barcode]
                try is [] = Just is
                try (Nothing:is) ('?':bs) = try (is++[Nothing]) bs
                try (Just i:is) ('?':bs) = try (is++[Just i]) bs
                try (Nothing:is) (b:bs) = try (is++[Just b]) bs
                try (Just i:is) (b:bs)
                    | i == b = try (is++[Just i]) bs
                    | otherwise = Nothing
            in head . filter (\len -> try (replicate len Nothing) barcode /= Nothing) $ tries
        answer = sum . map solve1 . lines $ input
    print answer

day4_2 = do
    input <- readFile "input/day4.txt"
    let solve1 barcode =
            let tries = [1..length barcode]
                try is [] = Just is
                try (Nothing:is) ('?':bs) = try (is++[Nothing]) bs
                try (Just i:is) ('?':bs) = try (is++[Just i]) bs
                try (Nothing:is) (b:bs) = try (is++[Just b]) bs
                try (Just i:is) (b:bs)
                    | i == b = try (is++[Just i]) bs
                    | otherwise = Nothing
            in head . filter (\len -> try (replicate len Nothing) barcode /= Nothing) $ tries
        answer = solve1 . filter (/='\n') $ input
    print answer
