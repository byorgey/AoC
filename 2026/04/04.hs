#!/usr/bin/env stack
-- stack --resolver lts-24.69 script --package containers --package split --package array

{-# LANGUAGE LambdaCase #-}

import Control.Applicative ((<|>))
import Control.Arrow (second, (***), (>>>))
import Control.Monad (guard)
import Data.Foldable (foldrM)
import Data.List (find)
import Data.List.Split (chunksOf)
import Data.Maybe (fromJust, isJust)

main =
  interact $
    readInput
      >>> applyAll [solveA, solveB]
      >>> map show
      >>> unlines

type Color = Char
type Barcode = [Maybe Color]
type Input = [Barcode]

readInput :: String -> Input
readInput = lines >>> map readBarcode

readBarcode :: String -> Barcode
readBarcode = map readColor

readColor :: Char -> Maybe Color
readColor = \case
  '?' -> Nothing
  c -> Just c

type Output = Int

solveA, solveB :: Input -> Output
solveA = map minrep >>> sum
solveB = concat >>> minrep

------------------------------------------------------------

minrep :: Barcode -> Int
minrep b = find' ((`chunksOf` b) >>> foldrM overlay (repeat Nothing) >>> isJust) [1 ..]

-- Try to overlay two barcodes, and produce the
-- minimal one that matches both, if they can possibly match.
overlay :: Barcode -> Barcode -> Maybe Barcode
overlay = zipWithLM overlayColor
 where
  overlayColor :: Maybe Color -> Maybe Color -> Maybe (Maybe Color)
  overlayColor (Just c) (Just d) = Just c <$ guard (c == d)
  overlayColor c d = Just (c <|> d)

------------------------------------------------------------

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs

find' :: (a -> Bool) -> [a] -> a
find' p = find p >>> fromJust

zipWithLM :: Applicative m => (a -> a -> m a) -> [a] -> [a] -> m [a]
zipWithLM _ [] ys = pure ys
zipWithLM _ xs [] = pure xs
zipWithLM f (x : xs) (y : ys) = (:) <$> f x y <*> zipWithLM f xs ys
