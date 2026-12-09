module Main (main) where

import qualified Data.Set as S
import System.Exit (ExitCode (..), exitWith)
import System.IO (isEOF)

data Map = Map {cells :: S.Set (Int, Int), size :: Int}

main :: IO ()
main = do
    cellMap <- processInput
    print $ countSquares cellMap

countSquares :: Map -> Int
countSquares Map{cells, size} = sum $ do
    x <- [0 .. size]
    y <- [0 .. size]
    pure $ go (x, y) 1
  where
    go :: (Int, Int) -> Int -> Int
    go (x, y) k
        | (x + k) < size && (y + k < size) =
            go (x, y) (k + 1)
                + sum
                    ( do
                        l <- [0 .. k - 1]
                        pure $ fromEnum ((S.member (x, y + l) cells, S.member (x + k - l, y) cells, S.member (x + l, y + k) cells, S.member (x + k, y + k - l) cells) == (True, True, True, True))
                    )
        | otherwise = 0

data Cell = Empty | Full

readCell :: Char -> Maybe Cell
readCell '.' = Just Empty
readCell '#' = Just Full
readCell _ = Nothing

processInput :: IO Map
processInput = array2dToMap <$> readInput

readInput :: IO [[Cell]]
readInput =
    isEOF >>= \case
        True -> return []
        _ ->
            getLine >>= \s -> case (s, mapM readCell s) of
                ("", _) -> readInput
                (_, Just row) -> (row :) <$> readInput
                (_, Nothing) -> exitWith (ExitFailure 1)

array2dToMap :: [[Cell]] -> Map
array2dToMap cells = Map (go 0 cells) (length cells)
  where
    go _ [] = S.empty
    go y (row : rows) =
        foldr
            ( \(x, cell) set -> case cell of
                Empty -> set
                Full -> S.insert (x, y) set
            )
            (go (y + 1) rows)
            (zip [0 ..] row)
