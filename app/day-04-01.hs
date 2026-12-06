import qualified Data.Set as Set
import qualified Data.Map.Strict as Map

patternExists :: [Char] -> Int -> Bool
patternExists code len = not (collisionFound Map.empty matchedPairs)
    where
        matchedPairs = [ (i `mod` len, c) | (i, c) <- zip [0 ..] code, c /= '?']

        collisionFound :: Map.Map Int Char -> [(Int, Char)] -> Bool
        collisionFound mp ((i, c):xs) = case i `Map.lookup` mp of
                                             Just b -> b /= c || collisionFound mp xs
                                             Nothing -> collisionFound (Map.insert i c mp) xs
        collisionFound _ _ = False


minimalPatternLen :: [Char] -> Int
minimalPatternLen code = head [x | x <- [1 .. (length code)], patternExists code x]

main :: IO ()
main = do
        input <- getContents
        let codes = lines input
        print (sum (map minimalPatternLen codes))

        let longCode = concat codes
        print (minimalPatternLen longCode)
