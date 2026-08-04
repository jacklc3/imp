-- | Exact credal inference via a symbolic (multilinear-polynomial) semiring.
--
--   Bounds are extracted by optimizing the objective over the parameter box corners.
--
--   Throws an error if the evidence is unsatisfiable, i.e. the credal set is empty.
--
--   Corner feasibility is decided numerically, so a probability below @1e-15@
--   of the polynomial's coefficient scale is treated as infeasible and dropped.
module Imp.Inference.Symbolic
  ( marginalSymbolic
  , intervalProbabilitySymbolic
  , intervalExpectationSymbolic
  ) where

import Data.Bits (bit, testBit, clearBit, (.|.))
import Data.Bool (bool)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.BDD.Compile (compile)
import Imp.BDD.WMC (Weight(..), wmcBatch)
import Imp.DSL (Imp)
import Imp.Semiring

-- | A constant polynomial.
polyConst :: Double -> PolyS
polyConst p = PolyS (if p == 0 then Map.empty else Map.singleton 0 p)

-- | The polynomial reading of the variable weights.
polyWeights :: Weight -> (PolyS, PolyS)
polyWeights w = case w of
  Prob p   -> (polyConst (1 - p), polyConst p)
  Knight i -> ( PolyS (Map.fromList [(0, 1), (bit i, -1)])
              , PolyS (Map.singleton (bit i) 1) )

-- | Each value's count polynomial together with the total-mass polynomial.
compilePolys :: Ord a => Imp g a -> (Map a PolyS, PolyS)
compilePolys prog =
  let (mgr, weights, _, worlds) = compile prog
      counts = wmcBatch polyWeights mgr weights worlds
  in (counts, sumS (Map.elems counts))

-- | Exact per-value marginal bounds, computed symbolically.
marginalSymbolic :: Ord a => Imp g a -> Map a (Double, Double)
marginalSymbolic prog =
  let (counts, total) = compilePolys prog
  in optimizeRatio total <$> counts

-- | Exact lower and upper probability of an event, computed symbolically.
intervalProbabilitySymbolic :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilitySymbolic prog predicate =
  intervalExpectationSymbolic prog (bool 0 1 . predicate)

-- | Exact lower and upper expectation of a real-valued function, computed symbolically.
intervalExpectationSymbolic :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationSymbolic prog score =
  let (counts, total) = compilePolys prog
      aggr = sumS [polyConst (score v) .*. count | (v, count) <- Map.toList counts]
  in optimizeRatio total aggr

-- | Bounds over the feasible corners of the parameter box.
optimizeRatio :: PolyS -> PolyS -> (Double, Double)
optimizeRatio den num =
  let mask = foldl' (.|.) 0 (Map.keys (unPoly num) ++ Map.keys (unPoly den))
      free = [ i | i <- takeWhile (\i -> bit i <= mask) [0 ..], testBit mask i ]
      eps  = 1e-15 * sum (map abs (Map.elems (unPoly den)))
  in case cornerRatios eps free den num of
       []     -> error "No feasible probabilities"
       ratios -> (minimum ratios, maximum ratios)

-- | Ratio at every feasible corner reachable by fixing the free parameters to @0@ and @1@.
cornerRatios :: Double -> [Int] -> PolyS -> PolyS -> [Double]
cornerRatios eps [] den num =
  let constDen = constTerm den in [ constTerm num / constDen | constDen > eps ]
cornerRatios eps (i : rest) den num =
     cornerRatios eps rest (substPoly i False den) (substPoly i False num)
  ++ cornerRatios eps rest (substPoly i True  den) (substPoly i True  num)

-- | The constant term (value once every parameter is fixed).
constTerm :: PolyS -> Double
constTerm (PolyS m) = Map.findWithDefault 0 0 m

-- | Fix parameter @i@ to 0 or 1 in the polynomial.
substPoly :: Int -> Bool -> PolyS -> PolyS
substPoly i False (PolyS m) = PolyS (Map.filterWithKey (\mask _ -> not (testBit mask i)) m)
substPoly i True  (PolyS m) = PolyS (Map.filter (/= 0) (Map.mapKeysWith (+) (`clearBit` i) m))
