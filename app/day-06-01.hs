import Data.List (zipWith4)
import Data.List.Split (splitOn)

import Data.Maybe (isNothing)

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS

import Text.Read (readEither)

type Graph = (IM.IntMap IS.IntSet)

parseLine :: String -> Either String (Int, [Int])
parseLine s = case splitOn "-" s of
        [left, right] -> do
                src <- readEither left
                dsts <- mapM readEither (splitOn "," right)
                pure (src, dsts)
        _ -> Left "Parse error - no '-' in line"

addRoutes :: [(Int, [Int])] -> Graph
addRoutes routes = foldl' addRoute IM.empty routes
    where
        addRoute :: Graph -> (Int, [Int]) -> Graph
        addRoute mm (from, to) =
                let
                        -- Routes from source point to neighbours
                        mainRoutes = IM.insertWith IS.union from (IS.fromList to) mm
                 in
                        -- Routes from neighbours to the source point, appended to the mainRoutes
                        foldl' (\m t -> IM.insertWith IS.union t (IS.singleton from) m) mainRoutes to

neighbours :: Int -> Graph -> IS.IntSet
neighbours e mp = IM.findWithDefault IS.empty e mp

degree :: Int -> Graph -> Int
degree e mp = IS.size (e `neighbours` mp)

-- We form the grid in 2 steps:
-- 1. First we pick the arbitrary corner and then form the first row, going to the
--    nodes that have 2 or 3 neighbours (degree). If we've reached the node with 2 neighbours
--    we stop because we've found a second corner.
-- 2. Using the first row we can uniquely identify the second one - all we need to do is to find
--    a single neighbour that isn't in the previous row and not in the current one. That's exactly
--    what buildSecondaryRows does.
buildGrid :: Graph -> Either String [[Int]]
buildGrid mp = do
        corner <- findCorner
        firstRow <- buildFirstRow corner
        remaining <- buildSecondaryRows (repeat Nothing) firstRow
        pure (firstRow : remaining)
    where
        findCorner :: Either String Int
        findCorner = case IM.keys (IM.filter (\x -> IS.size x == 2) mp) of
                (a : _) -> Right a
                [] -> Left "Malformed grid - no corners found"

        buildFirstRow :: Int -> Either String [Int]
        buildFirstRow corner = do
                right <- pickInitialNeighbour corner
                rest <- traverseFirstRow corner right
                pure (corner : rest)

        pickInitialNeighbour :: Int -> Either String Int
        pickInitialNeighbour corner = case IS.elems (corner `neighbours` mp) of
                [a, _] -> Right a -- we expect exactly 2 neighbours at a corner
                _ -> Left "Malformed grid (not a corner?)"

        findNextNodeInFirstRow :: Int -> Int -> Either String Int
        findNextNodeInFirstRow prev current = case IS.elems candidates of
                [a] -> Right a
                [] -> Left "Malformed grid: Isolated node"
                _ -> Left "Malformed grid: too many neighbours"
            where
                candidates = IS.filter (\y -> y /= prev && degree y mp <= 3) (current `neighbours` mp)

        traverseFirstRow :: Int -> Int -> Either String [Int]
        traverseFirstRow prev current
                | degree current mp == 2 = Right [current]
                | otherwise = do
                        next <- findNextNodeInFirstRow prev current
                        rest <- traverseFirstRow current next
                        pure (current : rest)

        buildSecondaryRows :: [Maybe Int] -> [Int] -> Either String [[Int]]
        buildSecondaryRows prev current = do
                nodes <- makeNextRow prev current
                case nodes of
                        Nothing -> pure []
                        Just x -> do
                                remaining <- buildSecondaryRows (map Just current) x
                                pure (x : remaining)

        makeNextRow :: [Maybe Int] -> [Int] -> Either String (Maybe [Int])
        makeNextRow prev current = do
                -- Nodes here is [Either String Maybe Int] so we need to do the
                -- sequence twice to get to the Maybe [Int].
                -- 1. First sequence makes it Either String [Maybe Int]
                -- 2. Then <- "strips" the Either String, leaving [Maybe Int]
                -- 3. Second sequence nets the Maybe [Int]
                nodes <- sequence new
                case sequence nodes of
                        Just [] -> Left "Empty row"
                        Just row -> Right (Just row)
                        Nothing
                                | all isNothing nodes -> Right Nothing -- Reached the bottom
                                | otherwise -> Left "Incomplete row"
            where
                -- Trick here - we form two additional arrays:
                -- left:    Nothing | c1 | c2 | c3  |  ...  | c(N-1)  | cN
                -- current:      c1 | c2 | c3 | ... | c(N-1)| cN
                -- right:        c2 | c3 |    ...   | cN    | Nothing
                -- That way we can zip those lists and check left and right neighbours
                -- directly while filtering. For node C2 we'll get a tuple (C1, C2, C3).
                -- For edge nodes we will get (Nothing, C1, C2) or (CN-1, CN, Nothing).
                lefts = Nothing : map Just current
                rights = map Just (drop 1 current) ++ [Nothing]
                new :: [Either String (Maybe Int)]
                new = zipWith4 findDownNode prev lefts current rights

                findDownNode :: Maybe Int -> Maybe Int -> Int -> Maybe Int -> Either String (Maybe Int)
                findDownNode p l c r = case IS.elems $ IS.filter (\x -> Just x `notElem` [l, r, p]) (c `neighbours` mp) of
                        [a] -> Right (Just a)
                        [] -> Right Nothing -- Reached the bottonm
                        _ -> Left "Multiple downward neighbours"

findCoordinates :: [[Int]] -> [Int] -> [[Rational]]
findCoordinates grid m = [map fromIntegral [i, j, 1] | x <- m, (i, l) <- zip [0 :: Int ..] grid, (j, y) <- zip [0 :: Int ..] l, x == y]

det :: (Num a) => [[a]] -> a
det [[a, b, c], [d, e, f], [g, h, i]] = a * e * i + b * f * g + c * d * h - c * e * g - b * d * i - a * f * h
det [[a, b], [c, d]] = a * d - b * c
det _ = error "Unsupported matrix dimension"

minor :: (Num a) => [[a]] -> (Int, Int) -> a
minor m (i, j) = det [[x | (jj, x) <- zip [0 ..] c, jj /= j] | (ii, c) <- zip [0 ..] m, ii /= i]

transpose :: (Num a) => [[a]] -> [[a]]
transpose m = [[m !! j !! i | (j, _) <- zip [0 ..] c] | (i, c) <- zip [0 ..] m]

inverse :: (Fractional a) => [[a]] -> [[a]]
inverse m = transpose [[(sign * minor m (i, j)) / d | j <- [0 .. 2], let sign = (-1) ^ (i + j)] | i <- [0 .. 2]]
    where
        d = det m

multiply :: (Num a) => [[a]] -> [[a]] -> [[a]]
multiply m n = [[sum $ zipWith (*) row col | row <- mt] | col <- n]
    where
        mt = transpose m

fromCellToWorld :: [[Int]] -> [[Rational]] -> [Int] -> [[Rational]]
fromCellToWorld grid v p = (v `multiply` (inverse $ findCoordinates grid [1, 2, 3])) `multiply` (findCoordinates grid p)

main :: IO ()
main = do
        input <- getContents

        let parsedInput = case mapM parseLine (lines input) of
                Right x -> x
                Left msg -> error ("Error " ++ msg)

        let grid = case buildGrid $ addRoutes parsedInput of
                Right x -> x
                Left msg -> error ("Error " ++ msg)

        -- First we find the middle point of the grid (first part of a puzzle)
        let halfLength = length grid `div` 2
        print ((grid !! halfLength) !! halfLength)

        -- Second we find the coordinates of point 2026 in world coordinates
        let v = [[47, 30, 1], [29, 59, 1], [56, 35, 1]]
        print $ fromCellToWorld grid v [2026]
