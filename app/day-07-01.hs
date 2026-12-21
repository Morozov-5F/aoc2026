import Data.List.Split (wordsBy)

import qualified Data.Map.Strict as MP

import Text.Read (readEither)

import Data.Maybe (isJust)
import Debug.Trace (trace)

type Point = (Int, Int)

data Rule
        = At String Point
        | Relative String Point String
        | Between String String String
        deriving (Show, Eq)

parseInput :: String -> Either String [Rule]
parseInput strs = do
        rules <- sequence (map parseLine (lines strs))
        pure rules

parseLine :: String -> Either String Rule
parseLine s = case wordsBy (`elem` ", ") s of
        (node : "is" : rule) -> parseRule (node : rule)
        _ -> Left "That is invalid"
    where
        parseRule :: [String] -> Either String Rule
        parseRule (node : "at" : x : y : rest)
                | null rest = do
                        x' <- readEither x
                        y' <- readEither y
                        pure $ At node (x', y')
                | otherwise = Left ("'at' - command too long (extra '" ++ (unwords rest) ++ "')")
        parseRule (node : "between" : first : "and" : second : rest)
                | null rest = Right $ Between node first second
                | otherwise = Left ("'between' - command too long (extra '" ++ (unwords rest) ++ "')")
        parseRule (node : oX : oY : "from" : from : rest)
                | null rest = do
                        oX' <- readSigned oX
                        oY' <- readSigned oY
                        pure $ Relative node (oX', oY') from
                | otherwise = Left ("'from' - command too long (extra '" ++ (unwords rest) ++ "')")
        parseRule err = Left ("Unrecognised command: " ++ (unwords err))

        readSigned :: String -> Either String Int
        readSigned ('+' : xs) = readEither xs
        readSigned xs = readEither xs

evaluateRules :: [Rule] -> MP.Map String Point
evaluateRules rules = helper MP.empty
    where
        helper state
                | state == newState = state
                | otherwise = helper newState
            where
                newState = iteration state

                iteration :: MP.Map String Point -> MP.Map String Point
                iteration locations = foldl' evalLocation locations rules
                    where
                        evalLocation :: MP.Map String Point -> Rule -> MP.Map String Point
                        evalLocation locations' (At node coord) = case MP.lookup node locations' of
                                Just _ -> locations'
                                Nothing -> MP.insert node coord locations'
                        evalLocation locations' (Relative node (x, y) src) = case locs of
                                [Nothing, Just (sX, sY)] -> MP.insert node (sX + x, sY + y) locations'
                                [Just (nX, nY), Nothing] -> MP.insert src (nX - x, nY - y) locations'
                                _ -> locations'
                            where
                                locs = map (`MP.lookup` locations') [node, src]
                        evalLocation locations' (Between node first second) = case locs of
                                [Nothing, Just (fX, fY), Just (sX, sY)] -> MP.insert node ((sX + fX) `div` 2, (sY + fY) `div` 2) locations'
                                [Just (nX, nY), Nothing, Just (sX, sY)] -> MP.insert first (2 * nX - sX, 2 * nY - sY) locations'
                                [Just (nX, nY), Just (fX, fY), Nothing] -> MP.insert second (2 * nX - fX, 2 * nY - fY) locations'
                                -- We need to handle corner case here - we need to check other rules and analyze whether we
                                -- can deduce the first or second just by their relation to the known one. Sometimes we can.
                                -- For example, if we know that N is between F and S and we know that F is relative to S
                                -- by X then we can conclude that A is N - (X / 2) and B is N + (X / 2).
                                [Just (nX, nY), Nothing, Nothing] -> locations'
                                [Nothing, Just (fX, fY), Nothing] -> locations'
                                [Nothing, Nothing, Just (sX, sY)] -> locations'
                                _ -> locations'
                            where
                                locs = map (`MP.lookup` locations') [node, first, second]

resolved :: MP.Map String Point -> Rule -> Bool
resolved locations rule =
    case rule of
        At node _ ->
            MP.member node locations

        Relative node _ src ->
            MP.member node locations && MP.member src locations

        Between node first second ->
            MP.member node locations &&
            MP.member first locations &&
            MP.member second locations

-- Helpers for interactive session
sampleInput :: String
sampleInput = "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"

sampleInputParsed :: [Rule]
sampleInputParsed =
        [ At "A" (10606, 13707)
        , Relative "B" (17, -161) "A"
        , Relative "C" (-91, 60) "D"
        , At "E" (10379, 13888)
        , Relative "G" (0, 0) "H"
        , Between "SHOVEL" "F" "C"
        , At "F" (9960, 13817)
        , Between "D" "E" "B"
        ]

-- This case fails the algorithm. There are more like this.
sampleInputParsed' =
        [ At "C" (0, 0)
        , Relative "A" (2, 0) "B"
        , Between "A" "B" "C"
        ]

quickParse :: String -> [Rule]
quickParse s = case parseInput s of
        Left msg -> error msg
        Right x -> x

main :: IO ()
main = do
        input <- getContents

        let rules = case parseInput input of
                Right r -> r
                Left err -> error ("Unable to parse rules: " ++ err)

        let coordinates = evaluateRules rules
        let unresolved = filter (not . resolved coordinates) rules

        print $ MP.size coordinates
        putStrLn $ unlines [ show v | v <- unresolved ]
        putStrLn $ unlines [k ++ ": " ++ show v | (k, v) <- MP.toList coordinates]

        print $ (MP.!) coordinates "SHOVEL"
        print $ (MP.!) coordinates "X"
