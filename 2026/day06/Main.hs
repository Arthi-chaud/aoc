module Main (main) where

import Control.Monad
import Data.Bifunctor
import Data.Functor
import Data.IntMap (foldrWithKey)
import qualified Data.IntMap as M
import Data.List (find)
import qualified Data.Map as Mp
import Data.Maybe
import Debug.Trace
import System.Exit (ExitCode (..), exitWith)
import System.IO
import Text.Parsec

main :: IO ()
main = do
    links <- normalizeLinks <$> processInput
    print $ stripLayers links
    let m = getMap links

    forM_ orientationOptions $ \orientation -> do
        let one_coord = rotatePoint (fromJust $ Mp.lookup 1 m) orientation
            diff_coord = (fst light1Coord - fst one_coord, snd light1Coord - snd one_coord)
            get_coord i = (fst coord + fst diff_coord, snd coord + snd diff_coord)
              where
                coord = rotatePoint (fromJust $ Mp.lookup i m) orientation

        when (all (\(idx, coord) -> get_coord idx == coord) $ zip [1 ..] [light1Coord, light2Coord, light3Coord]) $
            print $
                get_coord 2026

type Map = Mp.Map Int (Int, Int)

light1Coord, light2Coord, light3Coord :: (Int, Int)
light1Coord = (47, 30)
light2Coord = (29, 59)
light3Coord = (56, 35)

orientationOptions :: [(Bool, Bool, Bool)]
orientationOptions = do
    swapX <- [True, False]
    swapY <- [True, False]
    rotate <- [True, False]
    return (swapX, swapY, rotate)

rotatePoint :: (Int, Int) -> (Bool, Bool, Bool) -> (Int, Int)
rotatePoint (x, y) (swapX, swapY, rotate) = (if swapX then -x' else x', if swapY then -y' else y')
  where
    (x', y') = if rotate then (y, x) else (x, y)

getMap :: Links -> Map
getMap links =
    snd $
        foldl
            (\(above, grid) y -> buildRow above y grid)
            (first (topLeft :) $ buildFirstRow topLeft 1 $ Mp.singleton topLeft (0, 0))
            [1 .. gridWidth - 1]
  where
    gridWidth = floor $ sqrt $ fromIntegral $ length links
    topLeft = head $ linksWithNConnections 2 links
    buildFirstRow :: Int -> Int -> Map -> ([Int], Map)
    buildFirstRow start idx grid
        | idx >= gridWidth = ([], grid)
        | otherwise = fromJust $ do
            rs <- M.lookup start links
            r <- find (\r -> not (Mp.member r grid) && countConnections r links <= 3) rs
            let grid' = Mp.insert r (0, idx) grid
            return (first (r :) $ buildFirstRow r (idx + 1) grid')
    buildRow :: [Int] -> Int -> Map -> ([Int], Map)
    buildRow rowAbove x grid
        | x >= gridWidth = ([], grid)
        | otherwise =
            foldr
                ( \(y, i) (is, g) -> fromJust $ do
                    below <- find (not . flip Mp.member g) =<< M.lookup i links
                    let grid' = Mp.insert below (x, y) g
                    return (below : is, grid')
                )
                ([], grid)
                (zip [0 ..] rowAbove)

-- buildRow start x y grid =

linksWithAtMostNConnections :: Int -> Links -> [Int]
linksWithAtMostNConnections n links = M.keys $ M.filter ((n >=) . length) links

linksWithNConnections :: Int -> Links -> [Int]
linksWithNConnections n links = M.keys $ M.filter ((n ==) . length) links

countConnections :: Int -> Links -> Int
countConnections k links = length $ fromJust $ M.lookup k links

removeLinks :: [Int] -> Links -> Links
removeLinks ns links = foldr (\l links' -> M.map (filter (l /=)) $ M.filterWithKey (\l' _ -> l /= l') links') links ns

stripLayers :: Links -> Int
stripLayers links = case linksWithAtMostNConnections 3 links of
    [a] -> a
    r -> stripLayers $ removeLinks r links

type Links = M.IntMap [Int]

normalizeLinks :: Links -> Links
normalizeLinks links = foldrWithKey (\l rs links' -> foldr (\r -> M.insertWith (++) r [l]) links' rs) links links

type Parser = Parsec String Links

parseLink :: Parser ()
parseLink = do
    l <- parseInt
    void $ char '-'
    rs <- sepEndBy1 parseInt (char ',')
    modifyState $ \links -> foldr (\r -> M.insertWith (++) l [r]) links rs

parseInt :: Parser Int
parseInt = read <$> many1 digit

processInput :: IO Links
processInput = go mempty
  where
    go links = do
        end <- isEOF
        if end
            then return links
            else do
                line <- getLine
                case runParser (parseLink >> getState) links line line of
                    Left err -> print err >> exitWith (ExitFailure 1)
                    Right links' -> go links'
