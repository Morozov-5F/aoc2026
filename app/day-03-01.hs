findAllSquares :: [[Char]] -> Int
findAllSquares [] = 0
findAllSquares xs = squaresOnRow 0 xs -- iterate all lines
 where
   squaresOnRow :: Int -> [[Char]] -> Int
   squaresOnRow _ [] = 0
   squaresOnRow r (y:ys) = (squaresOnRow (r + 1) ys) + squaresOnPos 0 (y:ys) y

squaresOnPos :: Int -> [[Char]] -> [Char] -> Int
squaresOnPos _ [] _ = 0
squaresOnPos _ _ [] = 0
squaresOnPos x ys (z:zs)
  | z == '#'  = squaresOnPos (x + 1) ys zs + count (map (checkSquare ys x) (findDistancesToAllTrees (z:zs) x))
  | otherwise = squaresOnPos (x + 1) ys zs

count [] = 0
count (y:ys)
  | y == True  = 1 + count ys
  | otherwise  = count ys

findDistancesToAllTrees :: [Char] -> Int -> [Int]
findDistancesToAllTrees [] _ = []
findDistancesToAllTrees (y:ys) x = helper x (x + 1) ys
  where
    helper _ _ [] = []
    helper x p (z:zs)
      | z == '#'  = [p - x] ++ helper x (p + 1) zs
      | otherwise = helper x (p + 1) zs

checkSquare :: [[Char]] -> Int -> Int -> Bool
checkSquare [] _ _ = False
checkSquare ys x l = ('#' == findCounterpart x l ys) && ('#' == findCounterpart (x + l) l ys)

-- Basically - is something at the symbol at X, Y + Stride equal to char?
findCounterpart :: Int -> Int -> [[Char]] -> Char
findCounterpart _ _ [] = 'x'
findCounterpart x stride (y:ys)
  | stride == 0  = findAt x 0 y
  | otherwise    = findCounterpart x (stride - 1) ys
  where
    findAt :: Int -> Int -> [Char] -> Char
    findAt _ _ [] = 'x'
    findAt x p (z:zs)
      | x == p    = z
      | otherwise = findAt x (p + 1) zs

main :: IO ()
main = do
  input <- getContents
  print (findAllSquares (lines input))
