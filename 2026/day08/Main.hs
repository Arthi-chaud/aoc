module Main (main) where

import Control.Monad
import Control.Monad.State (MonadState (get), evalState, modify)
import Data.Traversable
import Debug.Trace
import System.Exit
import System.IO
import qualified Text.Parsec as Parsec

data Input = Input {seed :: String, passwordLength :: Int, passwordStart :: Int} deriving stock (Eq, Show)

type Parser = Parsec.Parsec String ()

parseInt :: Parser Int
parseInt = read <$> Parsec.many1 Parsec.digit

parseSeed :: Parser String
parseSeed = void (Parsec.string "Seed: ") >> Parsec.many1 Parsec.lower
parsePasswordStart :: Parser Int
parsePasswordStart = void (Parsec.string "Password start: ") >> parseInt
parsePasswordLength :: Parser Int
parsePasswordLength = void (Parsec.string "Password length: ") >> parseInt

parseInput :: Parser Input
parseInput = do
    seed <- parseSeed
    void $ Parsec.char '\n'
    passwordStart <- parsePasswordStart
    void $ Parsec.char '\n'
    passwordLength <- parsePasswordLength
    return Input{..}

processInput :: IO Input
processInput = do
    inputLines <- unlines <$> getLines
    case Parsec.runParser parseInput () inputLines inputLines of
        Right i -> return i
        Left err -> print err >> exitWith (ExitFailure 1)
  where
    getLines = do
        end <- isEOF
        if end then pure [] else liftA2 (:) getLine getLines

main :: IO ()
main = do
    i <- processInput
    print $ computePasswordLazy i{passwordStart = i.passwordStart + 100000000000000}

computePasswordGreedy :: Input -> String
computePasswordGreedy i = evalState (go 1) i.seed
  where
    go step = do
        s <- get
        if length s >= i.passwordLength + i.passwordStart
            then pure (take i.passwordLength $ drop (i.passwordStart - 1) s)
            else do
                let newSuffix = reverse $ take step (drop (step - 1) s)
                modify (++ newSuffix)
                go (step + 1)

computePasswordLazy :: Input -> String
computePasswordLazy Input{..} =
    go
        <$> [passwordStart .. passwordStart + passwordLength - 1]
  where
    seedL = length seed
    go i
        | i <= seedL = seed !! (i - 1)
        | otherwise =
            let d = i - seedL
                k = floor ((sqrt (8.0 * (fromIntegral d :: Float) - 7.0) + 1.0) / 2)
                offset = d - ((k - 1) * k `div` 2)
             in go (2 * k - offset)
