#!/usr/bin/env stack
-- stack --resolver lts-24.69 script

{-# LANGUAGE RecordWildCards #-}

import BinarySearch (binary, search)
import Control.Category ((>>>))

main =
  interact $
    readInput
      >>> applyAll [solveA, solveB]
      >>> unlines

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs

data Input = Input
  { seed :: String
  , start :: Int
  , len :: Int
  }

readInput :: String -> Input
readInput = lines >>> map (words >>> last) >>> \[seed, start, len] -> Input seed (read start) (read len)

type Output = String

solveA, solveB :: Input -> Output
solveA (Input {..}) = take len (drop (start - 1) (extend seed (start + len - 1)))
solveB (Input {..}) = map (ix seed) . take len $ [fromIntegral start + ext ..]

------------------------------------------------------------
-- Part 1

step :: Int -> String -> String
step n s = s ++ reverse (take n (drop (n - 1) s))

extend :: String -> Int -> String
extend s l = go 1 s
 where
  go k s
    | length s >= l = s
    | otherwise = go (k + 1) (step k s)

------------------------------------------------------------
-- Part 2

ext :: Integer
ext = 100000000000000

-- Index into an infinitely extended seed string.
--
-- If the starting length of the string is l, after k steps the string has length l + 1 + 2 + 3 + ... + k
-- = l + k*(k+1)/2
-- and in particular the last k characters of the string were all copied in the kth step.
--
-- If we are looking for index i, we must find the biggest k (using e.g. binary search) such that
--
-- i = l + k*(k+1)/2 + j   where  j >= 1
--
-- i.e. index i was copied at step k+1.
--
-- Then index i was copied from index (k+1 + (k+1-j)), and we can recurse.

ix :: String -> Integer -> Char
ix s = go
 where
  l = fromIntegral (length s)
  go i
    | i <= l = s !! fromIntegral (i - 1)
    | otherwise = go (k + 1 + (k + 1 - j))
   where
    k = fst (search binary (\x -> i - l - x * (x + 1) `div` 2 < 1) 0 i)
    j = i - l - k * (k + 1) `div` 2
