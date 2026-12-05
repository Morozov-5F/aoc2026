import Data.List (tails)

type Point = (Int, Int)

mapToCoordinates :: [[Char]] -> [Point]
mapToCoordinates rows =
        [ (x, y)
        | (y, row) <- zip [0 ..] rows
        , (x, i) <- zip [0 ..] row
        , i == '#'
        ]

countSquares :: (Point -> [Point] -> Bool) -> [Point] -> Int
countSquares p mp =
        length
                [ ()
                | ((a, b) : rest) <- tails mp
                , let ys = [(c - a, d - b) | (c, d) <- rest]
                , (x : xs) <- tails ys
                , p x xs
                ]

containsSquare :: Point -> [Point] -> Bool
containsSquare a xs = (ar `elem` xs) && ((ar `add` a) `elem` xs)
    where
        ar = rotate90 a

containsAASquare :: Point -> [Point] -> Bool
containsAASquare a xs
        | snd a == 0 = containsSquare a xs
        | otherwise = False

add :: Point -> Point -> Point
add (a, b) (c, d) = (a + c, b + d)

rotate90 :: Point -> Point
rotate90 (x, y)
        | x >= 0 = (-y, x)
        | otherwise = (y, -x)

main :: IO ()
main = do
        input <- getContents
        let coords = (mapToCoordinates (lines input))
        print (countSquares containsAASquare coords)
        print (countSquares containsSquare coords)
