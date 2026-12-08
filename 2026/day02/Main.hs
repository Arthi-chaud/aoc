module Main (main) where

import Data.List (sortOn)
import Data.Ord
import System.Exit (ExitCode (ExitFailure), exitWith)

data Waypoint = Orange | Yellow | Green | Blue | Violet | Red deriving (Eq, Ord, Show, Enum)

readWaypoint :: Char -> Maybe Waypoint
readWaypoint = \case
    'r' -> Just Red
    'o' -> Just Orange
    'y' -> Just Yellow
    'g' -> Just Green
    'b' -> Just Blue
    'v' -> Just Violet
    _ -> Nothing

main :: IO ()
main = do
    program <- processInput
    -- PART 1
    print $ loop program series
    -- PART 2
    print $ loop (sortOn Down program) series

loop :: [Waypoint] -> [Waypoint] -> Int
loop [] _ = 0
loop _ [] = 0 -- Never happens
loop (wp : rest) (c : cs) = if wp == c then 1 + go (wp : rest) cs else go (wp : rest) (c : cs)
  where
    go (w : ws) (c : cs) =
        if wp == c
            then loop ws (c : cs)
            else 1 + go (w : ws) cs
    go [] _ = 0
    go _ [] = 0

series :: [Waypoint]
series = Red : Orange : Yellow : Green : Blue : Violet : series

processInput :: IO [Waypoint]
processInput =
    getLine >>= \l -> case mapM readWaypoint l of
        Just wp -> return wp
        Nothing -> exitWith $ ExitFailure 1
