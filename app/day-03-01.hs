import Data.List (tails)
import qualified Data.Set as Set

type Point = (Int, Int)

mapToCoordinates :: [[Char]] -> [Point]
mapToCoordinates rows =
        [ (x, y)
        | (y, row) <- zip [0 ..] rows
        , (x, i) <- zip [0 ..] row
        , i == '#'
        ]

countSquares :: (Point -> Point -> Bool) -> [Point] -> Int
countSquares predicate mp =
        length
                [ ()
                | (o : rest) <- tails mp
                , p <- rest
                , predicate o p
                ]

isAfter :: Point -> Point -> Bool
isAfter (x, y) (ox, oy) = (y, x) > (oy, ox)

containsSquare :: (Point -> Bool) -> Point -> Point -> Bool
containsSquare contains origin dest =
        corner `isAfter` origin
                && opposite `isAfter` origin
                && contains corner
                && contains opposite
    where
        a = dest `sub` origin
        ar = rotate90 a
        corner = origin `add` ar
        opposite = origin `add` (ar `add` a)

containsSquareAA :: (Point -> Point -> Bool) -> Point -> Point -> Bool
containsSquareAA predicate origin@(_, oy) dest@(_, ay)
        | oy /= ay = False
        | otherwise = predicate origin dest

add :: Point -> Point -> Point
add (a, b) (c, d) = (a + c, b + d)

sub :: Point -> Point -> Point
sub (a, b) (c, d) = (a - c, b - d)

rotate90 :: Point -> Point
rotate90 (x, y) = (-y, x)

main :: IO ()
main = do
        input <- getContents
        let coords = (mapToCoordinates (lines input))
        let coordsSet = Set.fromList coords
        let containsSquareOnList = containsSquare (`elem` coords)
        let containsSquareOnSet = containsSquare (`Set.member` coordsSet)

        print (countSquares (containsSquareAA containsSquareOnList) coords)
        print (countSquares containsSquareOnList coords)
        print (countSquares (containsSquareAA containsSquareOnSet) coords)
        print (countSquares containsSquareOnSet coords)
