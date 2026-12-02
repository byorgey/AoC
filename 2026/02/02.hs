#!/usr/bin/env stack
-- stack --resolver lts-24.69 script --package containers --package split --package array

import Control.Arrow ((>>>))
import Data.Char (isAlpha)
import Data.List (elemIndex, sort)
import Data.Maybe (fromJust)

main =
  interact $
    readInput
      >>> applyAll [solveA, solveB]
      >>> map show
      >>> unlines

type Input = [Int]

readInput :: String -> Input
readInput = filter isAlpha >>> map ((`elemIndex` ".oygbvr") >>> fromJust)

type Output = Int

solveA, solveB :: Input -> Output
solveA = (0 :) >>> (zipWith subtract <*> tail) >>> map (subtract 1 >>> (`mod` 6) >>> succ) >>> sum
solveB = sort >>> reverse >>> solveA

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
