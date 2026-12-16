module Main (main) where

import Control.Applicative
import Control.Monad
import Control.Monad.State
import Data.Char (isUpper)
import qualified Data.Map as Map
import System.Exit
import System.IO (isEOF)
import qualified Text.Parsec as Parsec

type NamedLocation = String

type Coord = (Int, Int)

type Instructions = Map.Map NamedLocation Position

data Position = Exact Coord | Relative NamedLocation Coord | Between NamedLocation NamedLocation
    deriving stock (Eq, Show)

type Parser = Parsec.Parsec String ()

processInput :: IO Instructions
processInput = do
    end <- isEOF
    if end
        then return mempty
        else do
            s <- getLine
            case Parsec.parse parseInstruction s s of
                Right (loc, pos) -> Map.insert loc pos <$> processInput
                Left err -> print err >> exitWith (ExitFailure 1)

parseNumber :: Parser Int
parseNumber = do
    isNeg <-
        Parsec.try (True <$ Parsec.char '-')
            <|> Parsec.try (False <$ Parsec.char '+')
            <|> pure False
    n <- read <$> Parsec.many1 Parsec.digit
    return $ if isNeg then -n else n

parseCoord :: Parser Coord
parseCoord = do
    x <- parseNumber
    void $ Parsec.char ','
    y <- parseNumber
    return (x, y)

parseNamedLocation :: Parser NamedLocation
parseNamedLocation = Parsec.many1 (Parsec.satisfy isUpper)

parseInstruction :: Parser (NamedLocation, Position)
parseInstruction = do
    loc <- parseNamedLocation
    void $ Parsec.string " "
    pos <- parsePosition
    return (loc, pos)

parsePosition :: Parser Position
parsePosition =
    Parsec.string "is "
        >> (Parsec.try parseExact <|> Parsec.try parseRelative <|> Parsec.try parseBetween)
  where
    parseExact = Parsec.string "at " >> Exact <$> parseCoord
    parseRelative = do
        coord <- parseCoord
        void $ Parsec.string " from "
        loc <- parseNamedLocation
        return $ Relative loc coord

    parseBetween = do
        void $ Parsec.string "between "
        left <- parseNamedLocation
        void $ Parsec.string " and "
        Between left <$> parseNamedLocation

main :: IO ()
main = do
    instrs <- processInput
    print $ computeCoord "SHOVEL" instrs

computeCoord :: NamedLocation -> Instructions -> Coord
computeCoord target instrs = evalState (computeCoordState target instrs) mempty

type St = State (Map.Map NamedLocation Coord)

computeCoordState :: NamedLocation -> Instructions -> St Coord
computeCoordState loc instrs = do
    m <- get
    case Map.lookup loc m of
        Just coord -> pure coord
        Nothing -> case Map.lookup loc instrs of
            Nothing -> error "Location is not in instruction set"
            Just instr -> do
                res <- case instr of
                    Exact coord -> pure coord
                    Relative otherLoc offset -> do
                        otherCoord <- computeCoordState otherLoc instrs
                        return (fst otherCoord + fst offset, snd otherCoord + snd offset)
                    Between l r -> do
                        (lcoord, rcoord) <- liftA2 (,) (computeCoordState l instrs) (computeCoordState r instrs)
                        let coord = ((fst lcoord + fst rcoord) `div` 2, (snd lcoord + snd rcoord) `div` 2)
                        pure coord
                res <$ modify (Map.insert loc res)
