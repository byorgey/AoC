#!/usr/bin/env stack
-- stack --resolver lts-24.69 script --package containers --package split --package array

{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ViewPatterns #-}

import Control.Arrow ((>>>))
import Data.Char (isDigit)
import Data.List (isInfixOf)
import Data.Set (Set)
import Data.Set qualified as S
import Text.Printf (printf)

main =
  interact $
    readInput
      >>> applyAll [solveA, solveB]
      >>> map show
      >>> unlines

type Input = [Button]
type Output = Int

solveA, solveB :: Input -> Output
solveA bs = sum (reachable bs 3 0)
solveB bs = sum (S.unions $ bfs (const False) (next press4 bs) (S.singleton 0))

------------------------------------------------------------
-- Data types + parsing

data Button
  = Append Int
  | Mult Int
  | Div Int
  | Replace Int Int
  | Oct
  | Bksp
  deriving (Show)

readButton :: String -> Button
readButton ('[' : (init -> b)) = case b of
  '*' : a -> Mult (read a)
  '/' : a -> Div (read a)
  "oct" -> Oct
  "bksp" -> Bksp
  _
    | "->" `isInfixOf` b -> Replace (read (takeWhile isDigit b)) (read (drop 2 . dropWhile isDigit $ b))
    | otherwise -> Append (read b)

readInput :: String -> Input
readInput = words >>> map readButton

-- Interpret button presses
press :: Button -> Int -> Int
press = \case
  Append d -> (+ d) . (* 10)
  Mult n -> (* n)
  Div n -> (`div` n)
  Replace x y -> replace x y
  Oct -> read . printf "%o"
  Bksp -> (`div` 10)

-- Button presses limited to 4 digits
press4 :: Button -> Int -> Int
press4 b n
  | n' >= 10000 = n
  | otherwise = n'
 where
  n' = press b n

-- Assume replace only operates on individual digits
replace :: Int -> Int -> Int -> Int
replace 0 y 0 = y
replace x y n = go x y n
 where
  go _ _ 0 = 0
  go x y n = 10 * go x y (n `div` 10) + (if n `mod` 10 == x then y else n `mod` 10)

------------------------------------------------------------

-- reachable bs k n = the set of all values reachable from n in at most k presses of buttons in bs
reachable :: [Button] -> Int -> Int -> Set Int
reachable bs k n
  | k == 0 = S.singleton n
  | otherwise = S.singleton n `S.union` S.unions (S.map (reachable bs (k - 1)) (next press bs n))

next :: (Button -> Int -> Int) -> [Button] -> Int -> Set Int
next p bs n = S.fromList [p b n | b <- bs]

------------------------------------------------------------
-- Utilities

bfs :: Ord a => (a -> Bool) -> (a -> Set a) -> Set a -> [Set a]
bfs isGoal next = bfs' S.empty
 where
  bfs' seen layer
    | S.null layer = []
    | any isGoal layer = [layer]
    | otherwise = layer : bfs' seen' layer'
   where
    layer' = foldMap next layer `S.difference` seen'
    seen' = S.union seen layer

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
