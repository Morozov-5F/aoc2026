-- Task is solved quite simple with modulo sum. Zip with combines
-- two lists (original one and original one plus starting red square)
-- and applies distance function to each pair. Then we sum those
-- distances
traversalDistance :: String -> Int
traversalDistance xs = sum (zipWith distance ('r' : xs) xs)

distance :: Char -> Char -> Int
distance a b
  | a == b    = 6
  | otherwise = (colorValue b - colorValue a) `mod` 6

colorValue :: Char -> Int
colorValue c
  | c == 'r' = 0
  | c == 'o' = 1
  | c == 'y' = 2
  | c == 'g' = 3
  | c == 'b' = 4
  | c == 'v' = 5


main :: IO ()
main = do
  contents <- getLine
  print (traversalDistance contents)
