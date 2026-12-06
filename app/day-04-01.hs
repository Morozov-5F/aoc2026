import qualified Data.Set as Set

patternExists :: [Char] -> Int -> Bool
patternExists code len = Set.size setOfPairs == Set.size setOfIndices
    where
        matchedPairs = [ (i `mod` len, c) | (i, c) <- zip [0 ..] code, c /= '?']
        setOfPairs = Set.fromList matchedPairs
        setOfIndices = Set.map fst setOfPairs

minimalPatternLen :: [Char] -> Int
minimalPatternLen code = head [x | x <- [1 .. (length code)], patternExists code x]

main :: IO ()
main = do
        input <- getContents
        let codes = lines input
        print (sum (map minimalPatternLen codes))

        let longCode = concat codes
        print (minimalPatternLen longCode)
