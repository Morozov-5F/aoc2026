import Data.List.Split (splitOn)
import Data.Maybe (fromMaybe)

import Data.List (sort)

import Debug.Trace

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
        right = (IS.elems (neighbours e mp)) !! 0
        down = (IS.elems (neighbours e mp)) !! 1

        firstRow = e : buildFirstRow right (IS.singleton e)

        buildFirstRow :: Int -> (IS.IntSet) -> [Int]
        buildFirstRow x vis
                | degree x mp == 2 = [x]
                | otherwise = let next = head [y | y <- (IS.elems (neighbours x mp)), not (y `IS.member` vis) && degree y mp <= 3] in x : buildFirstRow next (x `IS.insert` vis)

        buildSecondaryRows :: Int -> [Int] -> [[Int]]
        buildSecondaryRows start prevRow
                | null downCandidates = [currentRow]
                | otherwise = currentRow : buildSecondaryRows (downCandidates !! 0) currentRow
            where
                visited = IS.fromList prevRow

                currentRow = start : buildRow (rightCandidates !! 0) (drop 1 prevRow)

                rightCandidates = [x | x <- IS.elems (neighbours start mp), x /= start && not (x `elem` prevRow) && 1 == IS.size (IS.intersection (neighbours x mp) visited)]
                downCandidates = [x | x <- IS.elems (neighbours start mp), x /= start && not (x `elem` prevRow) && IS.null (IS.intersection (neighbours x mp) visited)]

                buildRow :: Int -> [Int] -> [Int]
                buildRow y [] = [y]
                buildRow y (v : vis)
                        | null validNeighbours = [y]
                        | otherwise = y : buildRow (validNeighbours !! 0) vis
                    where
                        validNeighbours = [n | n <- IS.elems (y `neighbours` mp), n /= v && (not $ IS.null $ IS.intersection (IS.fromList vis) (n `neighbours` mp))]

findCoordinates :: [[Int]] -> [Int] -> [[Rational]]
findCoordinates grid m = [map fromIntegral [i, j, 1] | x <- m, (i, l) <- zip [0 ..] grid, (j, y) <- zip [0 ..] l, x == y]

det :: (Num a) => [[a]] -> a
det [[a, b, c], [d, e, f], [g, h, i]] = a * e * i + b * f * g + c * d * h - c * e * g - b * d * i - a * f * h
det [[a, b], [c, d]] = a * d - b * c
det _ = 0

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
        let corners = [fst x | x <- IM.toList routes, IS.size (snd x) == 2]
        let grid = buildGrid (head corners) routes

        -- First we find the middle point of the grid (first part of a puzzle)
        let halfLength = length grid `div` 2
        print ((grid !! halfLength) !! halfLength)

        -- Second we find the coordinates of point 2026 in world coordinates
        let v = [[47, 30, 1], [29, 59, 1], [56, 35, 1]]
        print $ fromCellToWorld grid v [2026]
