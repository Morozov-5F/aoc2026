import qualified Data.Set as Set

printWithSeed :: Int -> [Char] -> [Char]
printWithSeed _ [] = []
printWithSeed len s = take len (cycle s)

minimalCodeCost :: [Char] -> Int
minimalCodeCost code = minimum (codeCosts code)

codeCosts :: [Char] -> [Int]
codeCosts code = [ cost | (cost, prefix)  <- [ (n, take n code) | n <- [length al .. length code]], commandCorrect code al prefix]
  where
    al = Set.toList (alphabet code)

commandCorrect :: [Char] -> [Char] -> [Char] -> Bool
commandCorrect code al seed = not (null [result | candidate <- genCommand al seed, let result = printWithSeed (length code) candidate, matchesPattern code result])

alphabet :: [Char] -> Set.Set Char
alphabet s
  | Set.null set = 'r' `Set.insert` set
  | otherwise    = set
  where
    set = '?' `Set.delete` (Set.fromList s)

matchesPattern :: [Char] -> [Char] -> Bool
matchesPattern (x : xs) (y : ys)
        | x == y || x == '?' || y == '?' = matchesPattern xs ys
        | otherwise = False
matchesPattern [] [] = True
matchesPattern _ _ = False

genCommand :: [Char] -> [Char] -> [[Char]]
genCommand _ [] = [""]
genCommand al (t : ts) = helper al
    where
        helper [] = []
        helper (a : as)
                | t /= '?' = map (t :) (genCommand al ts)
                | otherwise = map (a :) (genCommand al ts) ++ helper as

main :: IO ()
main = do
        input <- getContents
        let codes = lines input
        print (sum (map minimalCodeCost codes))
