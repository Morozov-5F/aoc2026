import Data.List (sortBy)

-- Task is solved quite simple with modulo sum. Zip with combines
-- two lists (original one and original one plus starting red square)
-- and applies distance function to each pair. Then we sum those
-- distances
traversalDistance :: [Int] -> Int
traversalDistance xs = sum (zipWith distance (colorValue 'r' : xs) xs)

distance :: Int -> Int -> Int
distance a b
  | a == b    = 6
  | otherwise = (b - a) `mod` 6

colorValue :: Char -> Int
colorValue c
  | c == 'r'  = 0
  | c == 'o'  = 1
  | c == 'y'  = 2
  | c == 'g'  = 3
  | c == 'b'  = 4
  | c == 'v'  = 5
  | otherwise = error ("Invalid color")

-- Second part of puzzle is solved by sorting the input keeping reds in the
-- beginning and then running the same algorithm.
sortCmp :: Int -> Int -> Ordering
sortCmp 0 _ = LT
sortCmp _ 0 = GT
sortCmp a b = compare b a

main :: IO ()
main = do
  input <- getLine
  print (traversalDistance (map colorValue input))
  print (traversalDistance (sortBy sortCmp (map colorValue input)))
