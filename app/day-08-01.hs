import Data.List (stripPrefix)
import Text.Read (readEither)

getPassword :: String -> Int -> Int -> String
getPassword seed start len = take len $ drop (start - 1) $ expandSeed seed (start + len)

expandSeed :: String -> Int -> String
expandSeed seed len = step seed 1
    where
        initialLen = length seed

        step :: String -> Int -> String
        step seed' n
                | seedLen initialLen (n - 1) >= len = seed'
                | otherwise = step (seed' ++ reverse (take n $ drop (n - 1) seed')) (n + 1)

seedLen :: Int -> Int -> Int
seedLen initLen iter = initLen + iter * (iter + 1) `div` 2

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
