#!/usr/bin/env stack
-- stack --resolver lts-24.69 script --package containers --package split --package array

{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TupleSections #-}

import Control.Arrow ((>>>))
import Data.List (sortOn)
import Data.Map (Map)
import Data.Map.Strict qualified as M
import Data.Ord (Down (..))

main =
  interact $
    readInput
      >>> applyAll [solveA, solveB]
      >>> map show
      >>> unlines

type Input = [Int]

readInput :: String -> Input
readInput = lines >>> map read

type Output = Int

solve :: Ord b => (Int -> b) -> Input -> Output
solve cmp = cardinality >>> M.assocs >>> sortOn (cmp . snd) >>> take 3 >>> map fst >>> product

solveA, solveB :: Input -> Output
solveA = solve Down
solveB = solve id

cardinality :: Ord a => [a] -> Map a Int
cardinality = map (,1) >>> M.fromListWith (+)

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
