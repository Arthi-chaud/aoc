module Main (main) where

import Control.Monad
import Control.Monad.State
import Data.Char
import Data.List (singleton)
import qualified Data.Set as S
import Numeric (showOct)
import System.Exit (ExitCode (..), exitWith)
import Text.Parsec (Parsec, between, digit, many1, runParser, string, try, (<|>))
import Text.Printf

main :: IO ()
main = do
    instrs <- processInput

    -- let combs = enumCombinations instrs 3
    -- let outputs = foldr (S.insert . evalInstructions 0) S.empty combs
    -- print $ sum outputs

    print $ sumAllReachableNumbers instrs

sumAllReachableNumbers :: [Instruction] -> Int
sumAllReachableNumbers instrs = sum $ go (S.singleton 0) [0]
  where
    go visited [] = visited
    go visisted (curr : queue) = uncurry go $ foldr (\b (v, q) -> go'' b curr v q) (visisted, queue) instrs

    go'' b curr v q = let res = evalInstructions curr [b] in if not (S.member res v) then (S.insert res v, q ++ [res]) else (v, q)

enumCombinations :: [Instruction] -> Int -> [[Instruction]]
enumCombinations s n = enumCombination s =<< [0 .. n]

enumCombination :: [Instruction] -> Int -> [[Instruction]]
enumCombination _ 0 = []
enumCombination s 1 = fmap singleton s
enumCombination s n = do
    i <- s
    (i :) <$> enumCombination s (n - 1)

evalInstructions :: Int -> [Instruction] -> Int
evalInstructions n instrs = fst $ flip execState (n, show n) $ forM_ instrs runInstruction

type Microwave = State (Int, String)

modifyInt :: (Int -> Int) -> Microwave ()
modifyInt f = do
    (i, _) <- get
    let newI = f i
    when (newI < 10000) $
        modify $
            const (newI, show newI)

modifyStr :: (String -> String) -> Microwave ()
modifyStr f = do
    (_, s) <- get
    let newS = f s
    when (length newS < 5) $
        modify $
            const (read newS, newS)

runInstruction :: Instruction -> Microwave ()
runInstruction = \case
    Append n -> modifyInt (\i -> i * 10 + n)
    Mult n -> modifyInt (* n)
    Div n -> modifyInt (`div` n)
    Replace old new ->
        let
            oldC = intToDigit old
            newC = intToDigit new
         in
            modifyStr (fmap $ \c -> if c == oldC then newC else c)
    Oct -> do
        (i, _) <- get
        modifyStr $ const $ showOct i ""
    Bksp -> modifyInt (`div` 10)

instance Show Instruction where
    show = \case
        Bksp -> "[bksp]"
        Oct -> "[oct]"
        Replace l r -> printf "[%d->%d]" l r
        Mult n -> printf "[*%d]" n
        Div n -> printf "[/%d]" n
        Append a -> printf "[%d]" a

type Parser = Parsec String ()

data Instruction = Append Int | Mult Int | Div Int | Replace Int Int | Oct | Bksp

parseInstruction :: Parser Instruction
parseInstruction = do
    between
        (string "[")
        (string "]")
        $ try (Bksp <$ string "bksp")
            <|> try (Oct <$ string "oct")
            <|> try (Replace <$> (parseInt <* string "->") <*> parseInt)
            <|> try (string "/" >> (Div <$> parseInt))
            <|> try (string "*" >> (Mult <$> parseInt))
            <|> try (Append <$> parseInt)

parseInt :: Parser Int
parseInt = read <$> many1 digit

processInput :: IO [Instruction]
processInput = do
    sinstr <- words <$> getLine
    forM sinstr $ \s -> case runParser parseInstruction () s s of
        Left err -> print err >> exitWith (ExitFailure 1)
        Right instr -> pure instr
