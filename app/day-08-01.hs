import Data.List (stripPrefix)
import Text.Read (readEither)

getPassword :: String -> Int -> Int -> String
getPassword seed start len = [gc c | i <- [0 .. (len - 1)], let c = i + start]
    where
        gc i
                | i <= seedLen = seed !! (i - 1)
                | otherwise = gc nextI
            where
                seedLen = length seed
                n = iterNum (i - seedLen)
                nextI = n + iterLength n + seedLen - i

iterNum :: Int -> Int
iterNum num = ceiling ((sqrt (8 * (fromIntegral num) + 1) - 1) / 2)

iterLength :: Int -> Int
iterLength iter = iter * (iter + 1) `div` 2

parseInput :: [String] -> Either String (String, Int, Int)
parseInput input = case input of
        [seed, start, len] -> do
                seed' <- parseStrWithPrefix "Seed: " seed
                start' <- parseIntWithPrefix "Password start: " start
                len' <- parseIntWithPrefix "Password length: " len
                pure (seed', start', len')
        _ -> Left "Input too short"
    where
        parseStrWithPrefix :: String -> String -> Either String String
        parseStrWithPrefix pfx s = case stripPrefix pfx s of
                Just rest -> Right rest
                Nothing -> Left "unable to parse seed"

        parseIntWithPrefix :: String -> String -> Either String Int
        parseIntWithPrefix pfx s = case stripPrefix pfx s of
                Just rest -> readEither rest
                Nothing -> Left "unable to parse seed"

main :: IO ()
main = do
        input <- getContents
        let (seed, start, len) = case parseInput $ lines input of
                Right a -> a
                Left msg -> error ("Error: " ++ msg)

        print $ getPassword seed start len
        print $ getPassword seed (start + 100000000000000) len
