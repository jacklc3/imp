-- | Exact credal inference via a symbolic (multilinear-polynomial) semiring.
--
--   Exact bounds are extracted by optimizing the linear-fractional
--   objective over the parameter box.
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
  let (mgr, weights, _, events) = compile prog
      counts = wmcBatch polyWeights mgr weights events
  in (counts, sumS (Map.elems counts))

-- | Exact per-value marginal bounds, computed symbolically.
marginalSymbolic :: Ord a => Imp g a -> Map a (Double, Double)
marginalSymbolic prog =
  let (counts, total) = compilePolys prog
  in (\event -> optimizeRatio event total) <$> counts

-- | Exact lower and upper probability of an event, computed symbolically.
intervalProbabilitySymbolic :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilitySymbolic prog predicate =
  intervalExpectationSymbolic prog (bool 0 1 . predicate)

-- | Exact lower and upper expectation of a real-valued function, computed symbolically.
intervalExpectationSymbolic :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationSymbolic prog score =
  let (counts, total) = compilePolys prog
      event = sumS [polyConst (score v) .*. f | (v, f) <- Map.toList counts]
  in optimizeRatio event total

-- | Bounds over the feasible corners of the parameter box.
optimizeRatio :: PolyS -> PolyS -> (Double, Double)
optimizeRatio num den =
  let mask = foldl' (.|.) 0 (Map.keys (getPoly num) ++ Map.keys (getPoly den))
      free = [ i | i <- takeWhile (\i -> bit i <= mask) [0 ..], testBit mask i ]
  in case cornerRatios free num den of
       []     -> error "No feasible probabilities"
       ratios -> (minimum ratios, maximum ratios)

-- | Ratio at every feasible corner reachable by fixing the free parameters to @0@ and @1@.
cornerRatios :: [Int] -> PolyS -> PolyS -> [Double]
cornerRatios [] num den =
  let constDen = constTerm den in [ constTerm num / constDen | constDen > 0 ]
cornerRatios (i : rest) num den =
     cornerRatios rest (substPoly i False num) (substPoly i False den)
  ++ cornerRatios rest (substPoly i True  num) (substPoly i True  den)

-- | The constant term (value once every parameter is fixed).
constTerm :: PolyS -> Double
constTerm (PolyS m) = Map.findWithDefault 0 0 m

-- | Fix parameter @i@ to 0 or 1 in the polynomial.
substPoly :: Int -> Bool -> PolyS -> PolyS
substPoly i False (PolyS m) = PolyS (Map.filterWithKey (\mask _ -> not (testBit mask i)) m)
substPoly i True  (PolyS m) = PolyS (Map.filter (/= 0) (Map.mapKeysWith (+) (`clearBit` i) m))
