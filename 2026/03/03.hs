#!/usr/bin/env stack
-- stack --resolver lts-24.69 script --package containers --package split --package array

{-# LANGUAGE ImportQualifiedPost #-}

import Control.Arrow ((>>>))
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as S

main =
  interact $
    readInput
      >>> applyAll [solveA, solveB]
      >>> map show
      >>> unlines

type Input = [[Coord]]

-- There's gotta be a cooler way to do this
readInput :: String -> Input
readInput = lines >>> imap (\r -> imap (\c x -> if x == '#' then Just (r, c) else Nothing)) >>> map catMaybes

type Output = Int

solveA, solveB :: Input -> Output
solveA trees = count (isSquare treeSet) (concatMap pairs trees)
 where
  treeSet = S.fromList $ concat trees
solveB trees = count (isSquareAny treeSet) (pairs (concat trees)) `div` 2
 where
  treeSet = S.fromList $ concat trees

------------------------------------------------------------

type Coord = (Int, Int)

isSquare :: Set Coord -> (Coord, Coord) -> Bool
isSquare trees ((r, c1), (_, c2)) = (r + s, c1) `S.member` trees && (r + s, c2) `S.member` trees
 where
  s = c2 - c1

isSquareAny :: Set Coord -> (Coord, Coord) -> Bool
isSquareAny trees (t1@(r1, c1), t2@(r2, c2)) =
  let s = rot90 (r2 - r1, c2 - c1)
   in t1 .+ s `S.member` trees && t2 .+ s `S.member` trees

rot90 (r, c) = (c, -r)

(r1, c1) .+ (r2, c2) = (r1 + r2, c1 + c2)

------------------------------------------------------------
-- Utilities

imap :: (Int -> a -> b) -> [a] -> [b]
imap f = zipWith f [0 ..]

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs (x : xs) = map (x,) xs ++ pairs xs

count :: (a -> Bool) -> [a] -> Int
count p = filter p >>> length

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
