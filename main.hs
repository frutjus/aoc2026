{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Redundant if" #-}
{-# HLINT ignore "Use uncurry" #-}
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Array (Array)
import qualified Data.Array as Arr
import Data.List
import qualified Data.Ord as Ord (Down(Down))
import Data.Maybe (fromMaybe)
import Data.Char (digitToInt, intToDigit)
import Control.Monad.State
import Control.Applicative
import Text.Parsec hiding (State, optional, (<|>))
import Control.Monad (forM_, foldM)
import Data.Traversable (for)
import System.IO (hSetEncoding, stdout, utf8)

-- day 1

day1_1 = do
    input <- readFile "input/day1.txt"
    let ids :: [Int] = map read . lines $ input
    let freqs = Map.fromListWith (+) (map (,1) ids)
    let most_common = map fst. take 3 . sortOn (Ord.Down . snd) . Map.toList $ freqs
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

-- day 7

day7_1 = do
    input <- readFile "input/day7.txt"
    let parsed =
            let name = many1 upper
                number = (read :: String -> Int) <$> many1 digit
                offset = do
                    sign <- char '-' <|> char '+'
                    n <- number
                    if sign == '-'
                        then return (-n)
                        else return n
                coords_fixed = do
                    x <- number
                    char ','
                    y <- number
                    return (x,y)
                coords_offset = do
                    x <- offset
                    char ','
                    y <- offset
                    return (x,y)
                instruction_fixed = do
                    n <- name
                    string " is at "
                    coords <- coords_fixed
                    optional endOfLine
                    let f :: Map String (Int,Int) -> (Int, Int)
                        f locations = coords
                    return (n, f)
                instruction_offset = do
                    n1 <- name
                    string " is "
                    coords <- coords_offset
                    string " from "
                    n2 <- name
                    optional endOfLine
                    let f :: Map String (Int,Int) -> (Int, Int)
                        f locations =
                            let other = locations Map.! n2
                                x = fst other + fst coords
                                y = snd other + snd coords
                            in (x,y)
                    return (n1, f)
                instruction_between = do
                    n1 <- name
                    string " is between "
                    n2 <- name
                    string " and "
                    n3 <- name
                    optional endOfLine
                    let f :: Map String (Int,Int) -> (Int, Int)
                        f locations =
                            let other1 = locations Map.! n2
                                other2 = locations Map.! n3
                                x = (fst other1 + fst other2) `div` 2
                                y = (snd other1 + snd other2) `div` 2
                            in (x,y)
                    return (n1, f)
                instruction = choice [try instruction_fixed, try instruction_offset, try instruction_between]
                instructions = many1 instruction
            in parse instructions "" input
    case parsed of
        Left error -> print error
        Right instructions -> do
            let locations :: Map String (Int,Int) = Map.fromList [(n,loc) | (n,f) <- instructions, let loc = f locations]
                answer = locations Map.! "SHOVEL"
            print answer

type Day7Locations = Map String [([String],(Int,Int))]
type Day7Locator = Day7Locations -> String -> (Int, Int)
day7_2 = do
    input <- readFile "input/day7.txt"
    let parsed =
            let name = many1 upper
                number = (read :: String -> Int) <$> many1 digit
                offset = do
                    sign <- char '-' <|> char '+'
                    n <- number
                    if sign == '-'
                        then return (-n)
                        else return n
                coords_fixed = do
                    x <- number
                    char ','
                    y <- number
                    return (x,y)
                coords_offset = do
                    x <- offset
                    char ','
                    y <- offset
                    return (x,y)
                instruction_fixed = do
                    n <- name
                    string " is at "
                    coords <- coords_fixed
                    optional endOfLine
                    let f :: Day7Locator
                        f locations from = coords
                    return [(n, [], f)]
                instruction_offset = do
                    n1 <- name
                    string " is "
                    coords <- coords_offset
                    string " from "
                    n2 <- name
                    optional endOfLine
                    let f1 :: Day7Locator
                        f1 locations from =
                            let other:_ = [coords | (deps, coords) <- locations Map.! n2, from `notElem` deps]
                                x = fst other + fst coords
                                y = snd other + snd coords
                            in (x,y)
                        f2 :: Day7Locator
                        f2 locations from =
                            let this:_ = [coords | (deps, coords) <- locations Map.! n1, from `notElem` deps]
                                x = fst this - fst coords
                                y = snd this - snd coords
                            in (x,y)
                    return [(n1, [n2], f1), (n2, [n1], f2)]
                instruction_between = do
                    n1 <- name
                    string " is between "
                    n2 <- name
                    string " and "
                    n3 <- name
                    optional endOfLine
                    let f1 :: Day7Locator
                        f1 locations from =
                            let other1 = case [coords | (deps, coords) <- locations Map.! n2, from `notElem` deps] of
                                    thing:_ -> thing
                                    [] -> error from
                                other2:_ = [coords | (deps, coords) <- locations Map.! n3, from `notElem` deps]
                                x = (fst other1 + fst other2) `div` 2
                                y = (snd other1 + snd other2) `div` 2
                            in (x,y)
                    let f2 :: Day7Locator
                        f2 locations from =
                            let this:_ = [coords | (deps, coords) <- locations Map.! n1, from `notElem` deps]
                                other2:_ = [coords | (deps, coords) <- locations Map.! n3, from `notElem` deps]
                                x = 2 * fst this - fst other2
                                y = 2 * snd this - snd other2
                            in (x,y)
                    let f3 :: Day7Locator
                        f3 locations from =
                            let this:_ = [coords | (deps, coords) <- locations Map.! n1, from `notElem` deps]
                                other1:_ = [coords | (deps, coords) <- locations Map.! n2, from `notElem` deps]
                                x = 2 * fst this - fst other1
                                y = 2 * snd this - snd other1
                            in (x,y)
                    return [(n1, [n2,n3], f1), (n2, [n1,n3], f2), (n3, [n1,n2], f3)]
                instruction = choice [try instruction_fixed, try instruction_offset, try instruction_between]
                instructions = many1 instruction
            in parse instructions "" input
    case parsed of
        Left error -> do
            print error
            return Map.empty
        Right instructions -> do
            let locations :: Day7Locations = Map.fromListWith (++) [(n,[(deps, loc2)]) | (n,deps,f) <- concat instructions, let loc = f locations n, let loc2 = (0,0)]
            let answer = locations Map.! "X"
            print answer
            return locations


-- day 8

day8_1 = do
    input <- readFile "input/day8.txt"
    let input2 = "Seed: abcde\n\
                \Password start: 60\n\
                \Password length: 8"
    let [ ["Seed",seed]
         ,["Password start", password_start]
         ,["Password length", password_length]]
         = map (splitOn ": ") $ lines input
        step n = reverse . take n . drop (n-1) $ long_string
        long_string = seed ++ concatMap step [1..]
        password = take (read password_length) . drop (read password_start - 1) $ long_string
    print password
    return long_string

-- day 9

data Direction = North | South | West | East

day9_1 = do
    input_real <- readFile "input/day9.txt"
    let sample1 = "...#..\n\
                  \......\n\
                  \F...F.\n\
                  \L..7..\n\
                  \......\n\
                  \...#.."
        sample2 = "F-7\n\
                  \|#|\n\
                  \L-J"
        sample3 = "..........\n\
                  \.|.F..|...\n\
                  \..|....-..\n\
                  \...L.F-..J\n\
                  \L...#...-.\n\
                  \.....-...|\n\
                  \..7#L..|..\n\
                  \|.........\n\
                  \..||..-.-.\n\
                  \.........."
        input = input_real
    let width = length . head . lines $ input
        height = length . lines $ input
        mainboard = Arr.array ((1,1),(width,height)) [((c,r),v) | (r,row) <- zip [1..] $ lines input, (c,v) <- zip [1..] row]
        (!) = (Arr.!)
        pretty_print mb =
            forM_ [1..height] $ \r -> do
                forM_ [1..width] $ \c -> do
                    putChar $ mb ! (c,r)
                putStrLn ""
        in_bounds (c,r) = c >= 1 && c <= width && r >= 1 && r <= height
        is_blocked mb p from = if not (in_bounds p) then True else
            case (mb ! p, from) of
                ('#', _    ) -> True
                ('.', _    ) -> False
                ('|', North   ) -> False
                ('|', South ) -> False
                ('|', _    ) -> True
                ('-', West ) -> False
                ('-', East) -> False
                ('-', _    ) -> True
                ('F', South ) -> False
                ('F', East) -> False
                ('F', _    ) -> True
                ('7', South ) -> False
                ('7', West ) -> False
                ('7', _    ) -> True
                ('L', North   ) -> False
                ('L', East) -> False
                ('L', _    ) -> True
                ('J', North   ) -> False
                ('J', West ) -> False
                ('J', _    ) -> True
        is_connected mb p from = if not (in_bounds p) then False else
            case (mb ! p, from) of
                ('#', _    ) -> False
                ('.', _    ) -> False
                ('|', North   ) -> True
                ('|', South ) -> True
                ('|', _    ) -> False
                ('-', West ) -> True
                ('-', East) -> True
                ('-', _    ) -> False
                ('F', South ) -> True
                ('F', East) -> True
                ('F', _    ) -> False
                ('7', South ) -> True
                ('7', West ) -> True
                ('7', _    ) -> False
                ('L', North   ) -> True
                ('L', East) -> True
                ('L', _    ) -> False
                ('J', North   ) -> True
                ('J', West ) -> True
                ('J', _    ) -> False
        fix_trace (mb, changed_yet) (c,r) = if mb ! (c,r) /= '.' then (mb, changed_yet) else
            let blocked = map (\(p,from) -> is_blocked mb p from)
                              [((c,r-1), South), ((c-1,r), East), ((c+1,r), West), ((c,r+1), North)]
                connected = map (\(p,from) -> is_connected mb p from)
                              [((c,r-1), South), ((c-1,r), East), ((c+1,r), West), ((c,r+1), North)]
                new_trace = case blocked of {
                    [     True,
                     True,     False,
                          False     ]
                            -> 'F';
                    [     True,
                     False,    True,
                          False     ]
                            -> '7';
                    [     True,
                     False,    False,
                          True      ]
                            -> '-';
                    [     False,
                     True,     True,
                          False     ]
                            -> '|';
                    [     False,
                     True,     False,
                          True      ]
                            -> 'L';
                    [     False,
                     False,    True,
                          True      ]
                            -> 'J';
                    _ -> case connected of {
                    [     True,
                     True,     False,
                          False     ]
                            -> 'J';
                    [     True,
                     False,    True,
                          False     ]
                            -> 'L';
                    [     True,
                     False,    False,
                          True      ]
                            -> '|';
                    [     False,
                     True,     True,
                          False     ]
                            -> '-';
                    [     False,
                     True,     False,
                          True      ]
                            -> '7';
                    [     False,
                     False,    True,
                          True      ]
                            -> 'F';
                    _ -> '.'
                    }
                }
                changed_now = new_trace /= mb!(c,r)
            in (mb Arr.// [((c,r),new_trace)], changed_yet || changed_now)
        sweep mb = foldl' fix_trace (mb,False) (Arr.indices mainboard)
        keep_sweeping mb = case sweep mb of
            (new_mb, True) -> keep_sweeping new_mb
            (new_mb, False) -> new_mb
        base_print_time trace = case trace of
            '|' -> 2
            '-' -> 3
            'F' -> 5
            '7' -> 7
            'L' -> 11
            'J' -> 13
            '#' -> 0
            '.' -> 0
        position_factor (c,r) = 1 + (r-1) + 1000*(c-1)
        print_time p t = base_print_time t * position_factor p
        total_print_time mb = sum . map (uncurry print_time) $ Arr.assocs mb
        fixed_board = keep_sweeping mainboard
        answer = total_print_time fixed_board
    pretty_print fixed_board
    print answer

day9_2 = do
    hSetEncoding stdout utf8
    input_real <- readFile "input/day9.txt"
    let sample1 = "...#..\n\
                  \......\n\
                  \F...F.\n\
                  \L..7..\n\
                  \......\n\
                  \...#.."
        sample2 = "F-7\n\
                  \|#|\n\
                  \L-J"
        sample3 = "..........\n\
                  \.|.F..|...\n\
                  \..|....-..\n\
                  \...L.F-..J\n\
                  \L...#...-.\n\
                  \.....-...|\n\
                  \..7#L..|..\n\
                  \|.........\n\
                  \..||..-.-.\n\
                  \.........."
        input = input_real
    let width = length . head . lines $ input
        height = length . lines $ input
        mainboard = Arr.array ((1,1),(width,height)) [((c,r),v) | (r,row) <- zip [1..] $ lines input, (c,v) <- zip [1..] row]
        (!) = (Arr.!)
        pretty_print mb =
            forM_ [1..height] $ \r -> do
                forM_ [1..width] $ \c -> do
                    let sym = case mb ! (c,r) of
                            '|' -> '┃'
                            '-' -> '━'
                            'F' -> '┏'
                            '7' -> '┓'
                            'L' -> '┗'
                            'J' -> '┛'
                            '#' -> '▓'
                            '.' -> ' '
                    putChar sym
                putStrLn ""
        in_bounds (c,r) = c >= 1 && c <= width && r >= 1 && r <= height
        get_trace mb p = if in_bounds p then mb!p else '#'
        fix_trace :: Array (Int, Int) Char -> (Int, Int) -> [Array (Int, Int) Char]
        fix_trace mb (c,r) =
            let this = mb ! (c,r)
                new_traces = if this /= '.' then [this] else
                    let all = "|-F7LJ"
                        fits trace =
                            let fits_north = case (trace, get_trace mb (c,r-1)) of
                                    ('|', '.') -> True
                                    ('|', '|') -> True
                                    ('|', 'F') -> True
                                    ('|', '7') -> True
                                    ('|', _  ) -> False
                                    ('-', '.') -> True
                                    ('-', '-') -> True
                                    ('-', 'L') -> True
                                    ('-', 'J') -> True
                                    ('-', '#') -> True
                                    ('-', _  ) -> False
                                    ('F', '.') -> True
                                    ('F', '-') -> True
                                    ('F', 'L') -> True
                                    ('F', 'J') -> True
                                    ('F', '#') -> True
                                    ('F', _  ) -> False
                                    ('7', '.') -> True
                                    ('7', '-') -> True
                                    ('7', 'L') -> True
                                    ('7', 'J') -> True
                                    ('7', '#') -> True
                                    ('7', _  ) -> False
                                    ('L', '.') -> True
                                    ('L', '|') -> True
                                    ('L', 'F') -> True
                                    ('L', '7') -> True
                                    ('L', _  ) -> False
                                    ('J', '.') -> True
                                    ('J', '|') -> True
                                    ('J', 'F') -> True
                                    ('J', '7') -> True
                                    ('J', _  ) -> False
                                fits_south = case (trace, get_trace mb (c,r+1)) of
                                    ('|', '.') -> True
                                    ('|', '|') -> True
                                    ('|', 'L') -> True
                                    ('|', 'J') -> True
                                    ('|', _  ) -> False
                                    ('-', '.') -> True
                                    ('-', '-') -> True
                                    ('-', 'F') -> True
                                    ('-', '7') -> True
                                    ('-', '#') -> True
                                    ('-', _  ) -> False
                                    ('F', '.') -> True
                                    ('F', '|') -> True
                                    ('F', 'L') -> True
                                    ('F', 'J') -> True
                                    ('F', _  ) -> False
                                    ('7', '.') -> True
                                    ('7', '|') -> True
                                    ('7', 'L') -> True
                                    ('7', 'J') -> True
                                    ('7', _  ) -> False
                                    ('L', '.') -> True
                                    ('L', '-') -> True
                                    ('L', 'F') -> True
                                    ('L', '7') -> True
                                    ('L', '#') -> True
                                    ('L', _  ) -> False
                                    ('J', '.') -> True
                                    ('J', '-') -> True
                                    ('J', 'F') -> True
                                    ('J', '7') -> True
                                    ('J', '#') -> True
                                    ('J', _  ) -> False
                                fits_west = case (trace, get_trace mb (c-1,r)) of
                                    ('|', '.') -> True
                                    ('|', '|') -> True
                                    ('|', '7') -> True
                                    ('|', 'J') -> True
                                    ('|', '#') -> True
                                    ('|', _  ) -> False
                                    ('-', '.') -> True
                                    ('-', '-') -> True
                                    ('-', 'F') -> True
                                    ('-', 'L') -> True
                                    ('-', _  ) -> False
                                    ('F', '.') -> True
                                    ('F', '|') -> True
                                    ('F', '7') -> True
                                    ('F', 'J') -> True
                                    ('F', '#') -> True
                                    ('F', _  ) -> False
                                    ('7', '.') -> True
                                    ('7', '-') -> True
                                    ('7', 'F') -> True
                                    ('7', 'L') -> True
                                    ('7', _  ) -> False
                                    ('L', '.') -> True
                                    ('L', '|') -> True
                                    ('L', '7') -> True
                                    ('L', 'J') -> True
                                    ('L', '#') -> True
                                    ('L', _  ) -> False
                                    ('J', '.') -> True
                                    ('J', '-') -> True
                                    ('J', 'F') -> True
                                    ('J', 'L') -> True
                                    ('J', _  ) -> False
                                fits_east = case (trace, get_trace mb (c+1,r)) of
                                    ('|', '.') -> True
                                    ('|', '|') -> True
                                    ('|', 'F') -> True
                                    ('|', 'L') -> True
                                    ('|', '#') -> True
                                    ('|', _  ) -> False
                                    ('-', '.') -> True
                                    ('-', '-') -> True
                                    ('-', '7') -> True
                                    ('-', 'J') -> True
                                    ('-', _  ) -> False
                                    ('F', '.') -> True
                                    ('F', '-') -> True
                                    ('F', '7') -> True
                                    ('F', 'J') -> True
                                    ('F', _  ) -> False
                                    ('7', '.') -> True
                                    ('7', '|') -> True
                                    ('7', 'F') -> True
                                    ('7', 'L') -> True
                                    ('7', '#') -> True
                                    ('7', _  ) -> False
                                    ('L', '.') -> True
                                    ('L', '-') -> True
                                    ('L', '7') -> True
                                    ('L', 'J') -> True
                                    ('L', _  ) -> False
                                    ('J', '.') -> True
                                    ('J', '|') -> True
                                    ('J', 'F') -> True
                                    ('J', 'L') -> True
                                    ('J', '#') -> True
                                    ('J', _  ) -> False
                            in fits_north && fits_south && fits_west && fits_east
                    in filter fits all
            in map (\t -> mb Arr.// [((c,r), t)]) new_traces
        possible_boards = [head $ foldM fix_trace mainboard (Arr.indices mainboard)]
        base_print_time trace = case trace of
            '|' -> 2
            '-' -> 3
            'F' -> 5
            '7' -> 7
            'L' -> 11
            'J' -> 13
            '#' -> 0
            '.' -> 0
        position_factor (c,r) = 1 + (r-1) + 1000*(c-1)
        print_time p t = base_print_time t * position_factor p
        total_print_time mb = sum . map (uncurry print_time) $ Arr.assocs mb
        --fixed_board = keep_sweeping mainboard
        --answer = total_print_time fixed_board
    forM_ possible_boards $ \mb -> do
        putStrLn ""
        pretty_print mb
        putStrLn ""
    --print answer

-- day 11

day11_1 = do
    input <- readFile "input/day11.txt"
    let input2 = "acc = acc + 48 if acc < 460\n\
                \acc = 1538 - acc\n\
                \acc = 2109 - acc if acc > 1055\n\
                \acc = acc + 513\n\
                \acc = acc + -8 if acc > 1554\n\
                \acc = 3937 - acc\n\
                \acc = 4773 - acc if acc > 2385\n\
                \acc = acc + 1 if acc > 2380\n\
                \acc = 4765 - acc if acc < 2382\n\
                \acc = acc + -1 if acc < 2384\n\
                \acc = 4769 - acc if acc < 2385\n\
                \acc = acc + -359"
    let parsed =
            let number = do
                    sign <- char '-' <|> return '+'
                    n <- (read :: String -> Int) <$> many1 digit
                    if sign == '-'
                        then return (-n)
                        else return n
                addop = do
                    string "acc + "
                    n <- number
                    return (+n)
                subop = do
                    n <- number
                    string " - acc"
                    return (n-)
                cond = do
                    string " if acc "
                    pred <- (char '<' >> return (<)) <|> (char '>' >> return (>))
                    space
                    n <- number
                    return (\acc -> acc `pred` n)
                instruction = do
                    string "acc = "
                    op <- addop <|> subop
                    p <- cond <|> return (const True)
                    optional endOfLine
                    return (\acc -> if p acc then op acc else acc)
                software = many1 instruction
            in parse software "" input
    case parsed of
        Left error -> print error
        Right program -> do
            let answer = foldl' (flip ($)) 2026 program
            print answer
