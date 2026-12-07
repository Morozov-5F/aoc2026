import qualified Data.Set as Set

cmdAppend :: Int -> Int -> Int -> Int
cmdAppend num _ 0 =  num
cmdAppend num _ d = d * 10 + num

multiplyBy :: Int -> Int -> Int -> Int
multiplyBy num _ d = d * num

divideBy :: Int -> Int -> Int -> Int
divideBy num _ d = d `div` num

replaceWith :: Int -> Int -> Int -> Int
replaceWith what with 0
  | what == 0 = with
  | otherwise = 0
replaceWith what with ds =  ds + (with - what) * mask ds
  where
    mask 0 = 0
    mask x = let digit = x `mod` 10 in
               if digit == what
               then 1 + 10 * mask (x `div` 10)
               else 10 * mask (x `div` 10)

toOct :: Int -> Int -> Int -> Int
toOct _ _ ds = helper ds
  where
    helper 0 = 0
    helper x = x `mod` 8 + helper (x `div` 8) * 10

bksp :: Int -> Int -> Int -> Int
bksp _ _ ds = ds `div` 10

parseCommand :: [Char] -> (Int -> Int)
parseCommand ['[', a, ']'] = cmdAppend (read [a]) 0
parseCommand ['[','*', a, ']'] = multiplyBy (read [a]) 0
parseCommand ['[','/', a, ']'] = divideBy (read [a]) 0
parseCommand ['[', a, '-', '>', b, ']'] = replaceWith (read [a]) (read [b])
parseCommand "[oct]" = toOct 0 0
parseCommand "[bksp]" = bksp 0 0
parseCommand _ = error "Incorrect command"

allCommands :: [Int -> Int] -> Int -> Int -> [Int]
allCommands _ ds 0 = [ds]
allCommands funcs ds n = helper funcs
  where
    helper [] = []
    helper (f:fs) = allCommands funcs (f ds) (n - 1) ++ helper fs

main :: IO ()
main = do
  input <- getLine
  let commands = map parseCommand (words input)

  print (sum (Set.fromList (allCommands commands 0 3)))
