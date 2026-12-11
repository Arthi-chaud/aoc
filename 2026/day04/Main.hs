{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Applicative
import Control.Arrow
import Control.Monad.State
import Data.Functor ((<&>))
import Data.Maybe (isNothing)
import System.Exit (ExitCode (..), exitWith)
import System.IO

main :: IO ()
main = do
    -- barcodes <- processInput
    -- let res = getMaxSubsequenceLength <$> barcodes
    -- forM_ res print
    -- print $ sum res
    -- PART 2
    barcodes <- processInput <&> concat
    print $ getMaxSubsequenceLength barcodes

getMaxSubsequenceLength :: Barcode -> Int
getMaxSubsequenceLength bc = go 1
  where
    l = length bc
    go s
        | s >= l = l
        | otherwise = if isSubsequence (take s bc) bc then s else go (s + 1)

isSubsequence :: Barcode -> Barcode -> Bool
isSubsequence bc1 bc2 = evalState (go' 0 bc2) bc1
  where
    l = length bc1
    go' :: Int -> Barcode -> State Barcode Bool
    go' _ [] = pure True
    go' idx (c : bc) = do
        c' <- gets (\s -> s !! (idx `mod` l))
        if
            | isNothing c -> go' (idx + 1) bc
            | isNothing c' -> do
                modify (\s -> let (x, xs) = splitAt (idx `mod` l) s in x ++ c : drop 1 xs)
                go' (idx + 1) bc
            | c' == c -> go' (idx + 1) bc
            | otherwise -> pure False

data Color = Red | Orange | Yellow | Green | Blue | Violet deriving (Eq)

showBarcode :: [Maybe Color] -> String
showBarcode = (=<<) $ \case
    Nothing -> "?"
    Just Red -> "r"
    Just Orange -> "o"
    Just Yellow -> "y"
    Just Green -> "g"
    Just Blue -> "b"
    Just Violet -> "v"

type Barcode = [Maybe Color]

readColor :: Char -> Maybe Color
readColor = \case
    'r' -> Just Red
    'o' -> Just Orange
    'y' -> Just Yellow
    'g' -> Just Green
    'b' -> Just Blue
    'v' -> Just Violet
    _ -> Nothing

readBarcode :: String -> Maybe Barcode
readBarcode [] = Just []
readBarcode (c : cs) = (:) <$> (fmap Just (readColor c) <|> readHole c) <*> readBarcode cs
  where
    readHole :: Char -> Maybe (Maybe Color)
    readHole '?' = Just Nothing
    readHole _ = Nothing

processInput :: IO [Barcode]
processInput = do
    end <- isEOF
    if end
        then return []
        else
            getLine
                >>= ( readBarcode >>> \case
                        Just barcode -> (barcode :) <$> processInput
                        Nothing -> exitWith (ExitFailure 1)
                    )
