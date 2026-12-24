import Data.List (zipWith5)

deduceGrid :: [String] -> [String]
deduceGrid inp
        | inp == newGrid = inp
        | otherwise = deduceGrid newGrid
    where
        newGrid = iterGrid inp

iterGrid :: [String] -> [String]
iterGrid [] = []
iterGrid inp = iteration (repeat Nothing) inp
    where
        iteration :: [Maybe Char] -> [String] -> [String]
        iteration _ [] = []
        iteration prevLine (currentLine : rest) = (zipWith5 populate currentLine prevLine rightNxs nextLine leftNxs) : iteration (map Just currentLine) rest
            where
                currentLine' = (map Just currentLine)

                leftNxs = Nothing : currentLine'
                rightNxs = drop 1 currentLine' ++ [Nothing]
                nextLine = case rest of
                        (line : _) -> map Just line
                        [] -> repeat Nothing

                populate :: Char -> Maybe Char -> Maybe Char -> Maybe Char -> Maybe Char -> Char
                populate '.' u r d l = case reachable u r d l of
                        (True, True, False, False) -> 'L' -- Up and Right
                        (True, False, True, False) -> '|' -- Up and Down
                        (True, False, False, True) -> 'J' -- Up and Left
                        (False, True, True, False) -> 'F' -- Right and Down
                        (False, True, False, True) -> '-' -- Right and Left
                        (False, False, True, True) -> '7' -- Left and Down
                        _ -> case strictlyReachable u r d l of
                                (True, True, False, False) -> 'L' -- Up and Right
                                (True, False, True, False) -> '|' -- Up and Down
                                (True, False, False, True) -> 'J' -- Up and Left
                                (False, True, True, False) -> 'F' -- Right and Down
                                (False, True, False, True) -> '-' -- Right and Left
                                (False, False, True, True) -> '7' -- Left and Down
                                _ -> '.'
                populate c _ _ _ _ = c

                reachable up right down left =
                        ( up `elem` [Just '.', Just '|', Just 'F', Just '7']
                        , right `elem` [Just '.', Just '-', Just '7', Just 'J']
                        , down `elem` [Just '.', Just '|', Just 'L', Just 'J']
                        , left `elem` [Just '.', Just '-', Just 'F', Just 'L']
                        )

                strictlyReachable up right down left =
                        ( up `elem` [Just '|', Just 'F', Just '7']
                        , right `elem` [Just '-', Just '7', Just 'J']
                        , down `elem` [Just '|', Just 'L', Just 'J']
                        , left `elem` [Just '-', Just 'F', Just 'L']
                        )

gridCost :: [String] -> Int
gridCost g = foldl' charCost 0 [(i, j, c) | (i, line) <- zip [0 ..] g, (j, c) <- zip [0 ..] line]
    where
        charCost p (x, y, c) =
                p
                        + (1 + x + 1000 * y) * case c of
                                '|' -> 2
                                '-' -> 3
                                'F' -> 5
                                '7' -> 7
                                'L' -> 11
                                'J' -> 13
                                _ -> 0

printGrid :: [String] -> IO ()
printGrid g = mapM_ putStrLn g

sampleInput = "...#..\n......\nF...F.\nL..7..\n......\n...#..\n"

main :: IO ()
main = do
        input <- getContents
        let grid = deduceGrid $ lines input
        printGrid grid

        print $ gridCost grid
