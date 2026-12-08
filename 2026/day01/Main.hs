module Main (main) where

import Data.List (sortBy)
import qualified Data.Map as M
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (isEOF)
import Text.Read

main :: IO ()
main = do
    numbers <- processInput
    let occurences = foldr (\n occ -> M.insertWith (+) n (1 :: Int) occ) M.empty numbers
    let top3 =
            take 3
                $ sortBy
                    -- (\a b -> snd b `compare` snd a) PART 1
                    (\a b -> snd a `compare` snd b)
                $ M.toList occurences
    print top3
    print (product $ fmap fst top3)

processInput :: IO [Int]
processInput = do
    end <- isEOF
    if end
        then return []
        else do
            s <- getLine
            case (s, readMaybe s) of
                (_, Just n) -> (n :) <$> processInput
                ("", _) -> processInput
                (_, Nothing) -> exitWith (ExitFailure 1)
