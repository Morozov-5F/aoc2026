import Data.List.Split (splitOn)

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS

type Graph = (IM.IntMap IS.IntSet)

parseLine :: String -> (Int, [Int])
parseLine s = case splitOn "-" s of
        [left, right] -> (read left, map read (splitOn "," right))
        _ -> (0, [0])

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

-- oh brother, where do I start. This one is a bit of mouthful.
-- Basically we need to convert a topology (graph) to geometry (cell). To do so
-- we need to basically traverse the graph using specific rules.
--
-- So first we build a first row from the corner node. It has only two
-- neighbours. We pick one as a 'right' direction and one as 'down'.
-- Building first row means traversing 'right', every time picking
-- nodes with 3 neighbours (those are edge ones) until we hit another corner.
--
-- Then, for the 'down' node, again determine 'right' and 'down'. This
-- time the 'right' one is the one which is adjacent to a previous row
-- and the 'down' one - the one that doesn't have nodes neighbouring
-- to previous row. Then we build row - going 'right', picking nodes
-- that have neighbour from the previous row.
buildGrid :: Int -> Graph -> [[Int]]
buildGrid e mp = firstRow : buildSecondaryRows down firstRow
    where
        (right, down) = case IS.elems (e `neighbours` mp) of
                [a, b] -> (a, b)
                _ -> error "Malformed grid"

        firstRow = e : buildFirstRow e right

        buildFirstRow :: Int -> Int -> [Int]
        buildFirstRow prev x
                | degree x mp == 2 = [x]
                | otherwise = x : buildFirstRow x next
            where
                candidates = IS.filter (\y -> y /= prev && degree y mp <= 3) (x `neighbours` mp)
                next = case IS.elems candidates of
                        [a] -> a
                        _ -> error "Malformed grid"

        buildSecondaryRows :: Int -> [Int] -> [[Int]]
        buildSecondaryRows start (p : p' : ps)
                | IS.null downCandidates = [currentRow]
                | otherwise = currentRow : buildSecondaryRows ((IS.elems downCandidates) !! 0) currentRow
            where
                currentRow = start : buildRow ((IS.elems rightCandidates) !! 0) (p':ps)

                validNeighbours = p `IS.delete` (start `neighbours` mp)
                (rightCandidates, downCandidates) = IS.partition (\x -> p' `IS.member` (x `neighbours` mp)) validNeighbours

                buildRow :: Int -> [Int] -> [Int]
                buildRow y (current : next : rest) = y : buildRow nx (next : rest)
                    where
                        candidates = IS.filter (\x -> x /= current && (next `IS.member` (x `neighbours` mp))) (y `neighbours` mp)
                        nx = case IS.elems candidates of
                                [a] -> a
                                _ -> error "Malformed grid"
                buildRow y [_] = [y]
                buildRow _ [] = error "Grid invalid"
        buildSecondaryRows _ [_] = error "Malformed grid"
        buildSecondaryRows _ [] = error "Malformed grid"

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
        let routes = addRoutes $ map parseLine (lines input)
        let corner = case IM.keys (IM.filter (\x -> IS.size x == 2) routes) of
                        (a:_) -> a
                        [] -> error "Malformed grid"
        let grid = buildGrid corner routes

        -- First we find the middle point of the grid (first part of a puzzle)
        let halfLength = length grid `div` 2
        print ((grid !! halfLength) !! halfLength)

        -- Second we find the coordinates of point 2026 in world coordinates
        let v = [[47, 30, 1], [29, 59, 1], [56, 35, 1]]
        print $ fromCellToWorld grid v [2026]
