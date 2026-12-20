import Data.List.Split (wordsBy)

import qualified Data.Map.Strict as MP

import Text.Read (readEither)

import Debug.Trace (trace)

type Point = (Int, Int)

newtype Locations = Locations
        { getMap :: MP.Map String (String, Locations -> Maybe Point)
        }

parseLine :: String -> Either String (String, (String, Locations -> Maybe Point))
parseLine s = case wordsBy (`elem` ", ") s of
                (node:"is":rule) -> do
                  resolution <- parseRule rule
                  pure (node, resolution)
                _ -> Left "That is invalid"
    where
      parseRule :: [String] -> Either String (String, Locations -> Maybe Point)
      parseRule cmd@("at":x:y:rest)
          | null rest = do
             x' <- readEither x
             y' <- readEither y
             pure $ (unwords cmd, at (x', y'))
          | otherwise = Left ("'at' - command too long (extra '" ++ (unwords rest) ++ "')")
      parseRule cmd@("between":first:"and":second:rest)
       | null rest = Right $ (unwords cmd, between first second)
       | otherwise = Left ("'between' - command too long (extra '" ++ (unwords rest) ++ "')")
      parseRule cmd@(oX:oY:"from":node:rest)
        | null rest = do
            oX' <- readSigned oX
            oY' <- readSigned oY
            pure $ (unwords cmd, from (oX', oY') node)
        | otherwise = Left ("'from' - command too long (extra '" ++ (unwords rest) ++ "')")
      parseRule err = Left ("Unrecognised command: " ++ (unwords err))

      readSigned :: String -> Either String Int
      readSigned ('+':xs) = readEither xs
      readSigned xs = readEither xs

between :: String -> String -> Locations -> Maybe Point
between first second loc = do
        (x1, y1) <- resolveLocation first loc
        (x2, y2) <- resolveLocation second loc
        pure ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

at :: Point -> Locations -> Maybe Point
at point _ = Just point

from :: Point -> String -> Locations -> Maybe Point
from (offsetX, offsetY) node loc = do
        (x, y) <- resolveLocation node loc
        pure (x + offsetX, y + offsetY)

resolveLocation :: String -> Locations -> Maybe Point
resolveLocation node loc = case MP.lookup node (getMap loc) of
        Just (cmd, f) -> trace ("tracing node " ++ node ++", cmd '" ++ cmd ++ "'") (f loc)
        Nothing -> Nothing

-- Helpers for interactive session
sampleInput :: String
sampleInput = "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"

sampleInputParsed :: [(String, (Locations -> Maybe Point))]
sampleInputParsed =
        [ ("A", at (10606, 13707))
        , ("B", from (17, -161) "A")
        , ("C", from (-91, 60) "D")
        , ("E", at (10379, 13888))
        , ("G", from (0, 0) "H")
        , ("SHOVEL", between "F" "C")
        , ("F", at (9960, 13817))
        , ("D", between "E" "B")
        ]

quickParse :: String -> (String, (String, Locations -> Maybe Point))
quickParse s = case parseLine s of
  Left msg -> error msg
  Right (a, b) -> (a, b)

parseInput :: String -> Either String [(String, (String, Locations -> Maybe Point))]
parseInput strs = do
  rules <- sequence (map parseLine (lines strs))
  pure rules

main :: IO ()
main = do
        input <- getContents

        let rules = case parseInput input of
              Left err -> error ("Error" ++ err)
              Right x -> x

        let locations = Locations $ MP.fromList rules
        let showelLocation = case resolveLocation "SHOVEL" locations of
              Just a -> a
              Nothing -> error "'Shovel not found"

        print showelLocation

        let barellLocation = case resolveLocation "X" locations of
              Just a -> a
              Nothing -> error "Barrel not found"

        print barellLocation
