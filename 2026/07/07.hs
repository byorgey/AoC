#!/usr/bin/env stack
-- stack --resolver lts-24.69 script --package containers --package split --package array --package lens --package linearEqSolver

{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ViewPatterns #-}

import Control.Arrow ((>>>))
import Control.Lens (both, over)
import Data.Bifunctor (first)
import Data.List.Split (splitOn)
import Data.Map (Map)
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Ratio (Rational, numerator)
import Data.Set (Set)
import Data.Set qualified as S
import Data.Tuple (swap)
import Math.LinearEquationSolver as LE

-- import Data.Vector.Storable qualified as V
-- import Numeric.LinearAlgebra qualified as LA

main = do
  input <- readInput <$> getContents
  putStrLn $ solveA input
  putStrLn =<< solveB input

type Loc = String
data Fact = Fact Loc Desc
data Desc = At Coord | From Coord Loc | Between Loc Loc
type Input = [Fact]

readSigned :: String -> Int
readSigned = \case
  '+' : s -> read s
  s -> read s

readCoord :: String -> Coord
readCoord = splitOn "," >>> map readSigned >>> toPair

showCoord :: Show a => (a, a) -> String
showCoord (x, y) = show x ++ "," ++ show y

readFact :: String -> Fact
readFact (words -> (l : _ : f : rest)) = Fact l $ case f of
  "at" -> At (readCoord (head rest))
  "between" -> case rest of
    [l2, _, l3] -> Between l2 l3
  _ -> case rest of
    [_, l2] -> From (readCoord f) l2

readInput :: String -> Input
readInput = lines >>> map readFact

type Output = String

------------------------------------------------------------
-- Part 1

solveA :: Input -> Output
solveA = locMap >>> (M.! "SHOVEL") >>> showCoord

-- Just create a lazy, recursive map from locations to coordinates.
locMap :: [Fact] -> Map Loc Coord
locMap facts = m
 where
  m :: Map Loc Coord
  m = M.fromList $ map (\(Fact l desc) -> (l, interpDesc desc)) facts

  interpDesc :: Desc -> Coord
  interpDesc = \case
    At c -> c
    From c l -> c .+. (m M.! l)
    Between l2 l3 -> over both (`div` 2) ((m M.! l2) .+. (m M.! l3))

-- Actually, each fact establishes a _constraint_ between two or three
-- labelled points, without a particular direction.  Need to be able
-- to solve them no matter what direction the constraints go.

-- Note there exist things like e.g.
--
--   A is between B and C
--   D is between B and C
--
-- where B and C are not mentioned elsewhere.  The point is that we
-- must have A = D even without being able to determine the
-- coordinates of B and C.  So we have to solve the constraints
-- algebraically.
--
-- Make two variables representing the x and y coordinates of each
-- named point, and create two linear equations per constraint.
-- Should result in a very sparse system of equations.  Then solve for
-- the coordinates we want using Gaussian elimination.
--
-- First try, using `mkSparse`, `cgSolve` from https://hackage.haskell.org/package/hmatrix-0.20.2/docs/Numeric-LinearAlgebra.html#g:9
--
-- Works for SHOVEL on sample, but gives coordinates that are a bit
-- off for SHOVEL in input?  Is numerical instability the culprit here?
-- solveB facts = showCoord (round (sol V.! xx), round (sol V.! xy))
--  where
--   (locID, sys, rhs) = locSystem facts
--   sol = LA.cgSolve False sys rhs

--   x = locID M.! "SHOVEL"
--   xx = 2 * x
--   xy = 2 * x + 1

-- Attempt 2, using linearEqSolver which calls out to an SMT solver to
-- solve exactly over integers or rationals.  I used the Yices SMT solver.

solveB :: Input -> IO Output
solveB facts = do
  -- Apparently there are some "between" constraints that resolve to
  -- non-integer coordinates, because linearEqSolver says there are no
  -- solutions over the integers --- had to resort to solving over
  -- rationals!
  msol <- LE.solveRationalLinearEqs LE.Yices mat res
  case msol of
    Just sol -> pure $ showCoord (numerator (sol !! x), numerator (sol !! y))
    Nothing -> pure "No solution!?"
 where
  (locID, sys) = locSystem facts
  (mat, res) = systemToMatrix (2 * M.size locID) sys
  (x, y) = vars locID "X"

vars :: Map Loc LocID -> Loc -> (Int, Int)
vars locID loc = (2 * l, 2 * l + 1)
 where
  l = locID M.! loc

allLocs :: Fact -> [Loc]
allLocs (Fact l1 d) =
  l1 : case d of
    At _ -> []
    From _ l2 -> [l2]
    Between l2 l3 -> [l2, l3]

type LocID = Int

systemToMatrix :: Int -> [([(Int, LocID)], Int)] -> ([[Rational]], [Rational])
systemToMatrix n = unzip . map mkRow
 where
  mkRow :: ([(Int, LocID)], Int) -> ([Rational], Rational)
  mkRow (entries, r) = (map (maybe 0 fromIntegral . (m M.!?)) [0 .. n - 1], fromIntegral r)
   where
    m = M.fromList (map swap entries)

locSystem :: [Fact] -> (Map Loc LocID, [([(Int, LocID)], Int)])
locSystem facts = (locID, sys)
 where
  -- assign every named location a unique integer ID
  locID :: Map Loc Int
  locID = M.fromList . (`zip` [0 ..]) . S.toList . S.fromList . concatMap allLocs $ facts

  -- Create a (sparse) system of linear equations from the given facts
  sys :: [([(Int, LocID)], Int)]
  sys = concatMap mkEqs facts

  mkEqs :: Fact -> [([(Int, LocID)], Int)]
  mkEqs (Fact loc d) = case d of
    At (x, y) -> [([(1, l1x)], x), ([(1, l1y)], y)]
    From (x, y) loc2 ->
      let (l2x, l2y) = vars locID loc2
       in [ ([(1, l1x), (-1, l2x)], x)
          , ([(1, l1y), (-1, l2y)], y)
          ]
    Between loc2 loc3 ->
      let (l2x, l2y) = vars locID loc2
          (l3x, l3y) = vars locID loc3
       in [ ([(2, l1x), (-1, l2x), (-1, l3x)], 0)
          , ([(2, l1y), (-1, l2y), (-1, l3y)], 0)
          ]
   where
    (l1x, l1y) = vars locID loc

------------------------------------------------------------
-- Utilities

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs

toPair :: [a] -> (a, a)
toPair [x, y] = (x, y)

type Coord = (Int, Int)

(.+.) :: Coord -> Coord -> Coord
(x1, y1) .+. (x2, y2) = (x1 + x2, y1 + y2)
