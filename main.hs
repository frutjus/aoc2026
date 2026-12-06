import Data.Map (Map)
import qualified Data.Map as Map
import Data.Array (Array)
import qualified Data.Array as Arr
import Data.List
import Data.Ord (Down(Down))
import Data.Maybe (fromMaybe)
import Data.Char (digitToInt, intToDigit)
import Control.Monad.State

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

-- day 4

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

-- day 5

tooct :: Int -> String
tooct 0 = "0"
tooct n = aux n ""
    where
        aux 0 s = s
        aux n s = aux (n `div` 8) (intToDigit (n `mod` 8) : s)

day5_1 = do
    input <- readFile "input/day5.txt"
    let buttons = ("nop":) . map (tail . init) . words $ input
        tofunc :: String -> Int -> Int
        tofunc [d] = read . (++[d]) . show
        tofunc ['*',d] = (* digitToInt d)
        tofunc ['/',d] = (`div` digitToInt d)
        tofunc [d,'-','>',e] = read . map (\c -> if c == d then e else c) . show
        tofunc "oct" = read . tooct
        tofunc "bksp" = (`div` 10)
        tofunc "nop" = id
        ways = [(b1, b2, b3, n) | b1 <- buttons, b2 <- buttons, b3 <- buttons, let n = tofunc b3 . tofunc b2 . tofunc b1 $ 0]
        answer = sum . nub . map (\(_,_,_,n) -> n) $ ways
    print answer

day5_2 = do
    input <- readFile "input/day5.txt"
    let buttons = map (tail . init) . words $ input
        tofunc :: String -> Int -> Int
        tofunc [d] = read . (++[d]) . show
        tofunc ['*',d] = (* digitToInt d)
        tofunc ['/',d] = (`div` digitToInt d)
        tofunc [d,'-','>',e] = read . map (\c -> if c == d then e else c) . show
        tofunc "oct" = read . tooct
        tofunc "bksp" = (`div` 10)
        init_reached = Arr.listArray (0,9999) (replicate 10000 False)
        recurse :: [Int] -> State (Array Int Bool) ()
        recurse [] = return ()
        recurse ns = do
            reached <- get
            let next = nub [n' | n <- ns, b <- buttons, let n' = tofunc b n, n' <= 9999, not $ reached Arr.! n']
            mapM_ (\n -> modify (Arr.//[(n,True)])) next
            recurse next
        reached = execState (recurse [0]) init_reached
        answer = sum . map fst . filter snd . Arr.assocs $ reached
    print answer

-- day 6

splitOn :: (Eq a) => [a] -> [a] -> [[a]]
splitOn x xs = reverse $ aux x xs [] []
    where
        aux :: (Eq a) => [a] -> [a] -> [a] -> [[a]] -> [[a]]
        aux _ [] z zs = reverse z : zs
        aux w yss@(y:ys) z zs =
            case stripPrefix w yss of
                Just yss' -> aux w yss' [] (reverse z : zs)
                Nothing -> aux w ys (y:z) zs

iterateUntilM :: (Monad m) => (a -> m a) -> a -> (a -> m Bool) -> m [a]
iterateUntilM f s p = reverse <$> aux f s p [s]
    where
        aux f s p xs = do
            next <- f s
            check <- p next
            if not check
                then aux f next p (next:xs)
                else return (next:xs)

day6 input =
    let connections =
            let pairs = map (splitOn "-") . lines $ input
                --mx = maximum . concat . map (\[a,bs] -> read a : map read (splitOn "," bs)) $ pairs
                oneway_connections = map (\[a,bs] -> (read a, map read (splitOn "," bs))) pairs
                all_connections :: [(Int,[Int])] = [ab | (a,bs) <- oneway_connections, b <- bs, ab <- [(a,[b]),(b,[a])]]
                connections_map = Map.fromListWith (++) all_connections
            in fmap (,Nothing) connections_map
        iscorner :: ([Int], Maybe (Int,Int)) -> Bool = (==2) . length . fst
        isedge   :: ([Int], Maybe (Int,Int)) -> Bool = (==3) . length . fst
        isamidst :: ([Int], Maybe (Int,Int)) -> Bool = (==4) . length . fst
        -- pick a corner to treat as the top-left, without loss of generality
        topleft = fst . head . Map.assocs . Map.filter iscorner $ connections
        init_grid :: Map Int ([Int], Maybe (Int,Int))
                  = Map.adjust (\(bs,_) -> (bs, Just (0,0))) topleft
                  $ connections
        -- pick one edge adjacent to our top-left corner and treat it as the top edge
        mark_next_top i = do
            grid :: Map Int ([Int], Maybe (Int,Int)) <- get
            let (conns, Just (x,y)) = grid Map.! i
                next:_ = [neighbour | neighbour <- conns, let lkp = grid Map.! neighbour, snd lkp == Nothing, not . isamidst $ lkp]
            modify (Map.adjust (\(bs, Nothing) -> (bs, Just (x+1,y))) next)
            return next
        top_is_done i = do
            grid <- get
            return . iscorner $ grid Map.! i
        (top_edge, grid_w_top_edge) = runState (iterateUntilM mark_next_top topleft top_is_done) init_grid
        -- cascade down from the top edge, marking the rest of the grid systematically
        mark_next i = do
            grid :: Map Int ([Int], Maybe (Int,Int)) <- get
            let (conns, Just (x,y)) = grid Map.! i
                [next] = [neighbour | neighbour <- conns, let lkp = grid Map.! neighbour, snd lkp == Nothing]
            modify (Map.adjust (\(bs, Nothing) -> (bs, Just (x,y+1))) next)
            return next
        mark_next_row = mapM mark_next
        all_done (i:_) = do
            grid <- get
            return . iscorner $ grid Map.! i
        final_grid = execState (iterateUntilM mark_next_row top_edge all_done) grid_w_top_edge
    in final_grid

day6_1 = do
    input <- readFile "input/day6.txt"
    let grid = day6 input
        (mx,my) = maximum . map (fromMaybe (-1,-1) . snd) . Map.elems $ grid
        answer = fst . head . filter (\(_,(_,Just (x,y))) -> (x == mx `div` 2) && (y == my `div` 2)) . Map.assocs $ grid 
    print answer

sign :: Int -> Int
sign x = x `div` abs x

day6_2 = do
    input <- readFile "input/day6.txt"
    let (coord1, coord2, coord3) = ((47,30), (29,59), (56,35))
    let grid = day6 input
        mycoord1 = fromMaybe (-1,-1) . snd $ grid Map.! 1
        mycoord2 = fromMaybe (-1,-1) . snd $ grid Map.! 2
        mycoord3 = fromMaybe (-1,-1) . snd $ grid Map.! 3
        mycoord2026 = fromMaybe (-1,-1) . snd $ grid Map.! 2026
        --I checked visually that my coords ned to be flipped on both axes, so we multiply by -1
        translatex = fst coord1 - (fst mycoord1 * (-1))
        translatey = snd coord1 - (snd mycoord1 * (-1))
        answer = (fst mycoord2026 * (-1) + translatex, snd mycoord2026 * (-1) + translatey)
    print answer
