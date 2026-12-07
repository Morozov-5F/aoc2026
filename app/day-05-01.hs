import Numeric
import qualified Data.Set as Set

cmdAppend :: Int -> Int -> [Char] -> [Char]
cmdAppend num _ "0" = show num
cmdAppend num _ ds = ds ++ (show num)

multiplyBy :: Int -> Int -> [Char] -> [Char]
multiplyBy num _ ds = show ((read ds) * num)

divideBy :: Int -> Int -> [Char] -> [Char]
divideBy num _ ds = show ((read ds) `div` num)

replaceWith :: Int -> Int -> [Char] -> [Char]
replaceWith what with ds = [ if d == whatC then withC else d | d <- ds, let whatC = head (show what), let withC = head (show with)]

toOct :: Int -> Int -> [Char] -> [Char]
toOct _ _ ds = showOct (read ds :: Int) ""

bksp :: Int -> Int -> [Char] -> [Char]
bksp _ _ ds = let res = init ds in if null res then "0" else res

parseCommand :: [Char] -> ([Char] -> [Char])
parseCommand ['[', a, ']'] = cmdAppend (read [a]) 0
parseCommand ['[','*', a, ']'] = multiplyBy (read [a]) 0
parseCommand ['[','/', a, ']'] = divideBy (read [a]) 0
parseCommand ['[', a, '-', '>', b, ']'] = replaceWith (read [a]) (read [b])
parseCommand "[oct]" = toOct 0 0
parseCommand "[bksp]" = bksp 0 0
parseCommand _ = error "Incorrect command"

allCommands :: [[Char] -> [Char]] -> [Char] -> Int -> [Int]
allCommands _ ds 0 = [read ds :: Int]
allCommands funcs ds n = helper funcs
  where
    helper [] = []
    helper (f:fs) = allCommands funcs (f ds) (n - 1) ++ helper fs

main :: IO ()
main = do
  input <- getLine
  let commands = map parseCommand (words input)

  print (sum (Set.fromList (allCommands commands "0" 3)))
