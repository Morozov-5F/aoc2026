import Data.List (tails)
import Data.Maybe (listToMaybe)

findAllSquares :: [[Char]] -> Int
findAllSquares xs = sum [squaresOnPos ys | ys <- tails xs]

squaresOnPos :: [[Char]] -> Int
squaresOnPos (y : ys) =
        sum
                [ count (map (checkSquare (y : ys) col) (findDistancesToAllTrees (x : xs)))
                | (col, (x : xs)) <- zip [0 ..] (tails y)
                , x == '#'
                ]
squaresOnPos _ = 0

count :: [Bool] -> Int
count xs = length (filter id xs)

findDistancesToAllTrees :: [Char] -> [Int]
findDistancesToAllTrees (_ : xs) = [dist | (dist, c) <- zip [1 ..] xs, c == '#']
findDistancesToAllTrees _ = []

checkSquare :: [[Char]] -> Int -> Int -> Bool
checkSquare ys x l = bottomLeft == Just '#' && bottomRight == Just '#'
    where
        bottomLeft = findCounterpart x l ys
        bottomRight = findCounterpart (x + l) l ys

-- Basically - is something at the symbol at X, Y + Stride equal to char?
findCounterpart :: Int -> Int -> [[Char]] -> Maybe Char
findCounterpart x stride ys =
        case safeIndex ys stride of
                Just row -> safeIndex row x
                Nothing -> Nothing

safeIndex :: [a] -> Int -> Maybe a
safeIndex xs i
        | i >= 0 = listToMaybe (drop i xs)
        | otherwise = Nothing

main :: IO ()
main = do
        input <- getContents
        print (findAllSquares (lines input))
