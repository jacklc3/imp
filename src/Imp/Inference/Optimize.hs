-- | Approximate credal inference by gradient ascent over the Knightian
--   weights.  Values are inner approximations: every iterate is a point
--   inside the credal set, so they never overshoot the exact bounds.
module Imp.Inference.Optimize
  ( optimizeExpectation
  , optimizeProbability
  ) where

import Data.Bool (bool)
import Data.Ord (clamp)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V

import Imp.BDD.Compile (compile)
import Imp.BDD.WMC (Weight(..), wmcBatch)
import Imp.DSL (Imp)
import Imp.Semiring

-- | A constant dual number.
dualConst :: Double -> DualS
dualConst x = DualS x V.empty

-- | Dual number division returning zero on non-positive denominator.
dualDiv :: DualS -> DualS -> DualS
dualDiv (DualS a da) (DualS b db)
  | b <= 0    = DualS 0 (V.replicate (V.length da) 0)
  | otherwise = DualS (a / b) (V.zipWith (\a' b' -> (a' * b - a * b') / (b * b)) da db)

-- | The dual-number reading of the variable weights at the given parameters.
dualWeights :: V.Vector Double -> Weight -> (DualS, DualS)
dualWeights params w = case w of
  Prob p   -> (dualConst (1 - p), dualConst p)
  Knight i -> let p = params V.! i
                  k = length params
              in ( DualS (1 - p) (V.generate k (\j -> if j == i then -1 else 0))
                 , DualS p       (V.generate k (\j -> if j == i then  1 else 0)) )

-- | Gradient ascent over the Knightian variables to maximize expected score over
--   the credal set.
--
--   Returns @(weights, expectation)@ where @weights@ maps each Knightian
--   variable name to its optimized weight.
--
--   Stops early when the gradient magnitude falls below @1e-6@.
--
--   Use a negative learning rate for gradient /descent/ (minimization).
optimizeExpectation :: Ord a
                    => Imp g a
                    -> (a -> Double)
                    -> Int              -- ^ maximum steps
                    -> Double           -- ^ learning rate
                    -> (Map String Double, Double)
optimizeExpectation prog score steps lr =
  let (mgr, weights, knights, events) = compile prog
      go n params =
        let counts = wmcBatch (dualWeights params) mgr weights events
            aggr   = sumS [ dualConst (score v) .*. count | (v, count) <- Map.toList counts ]
            DualS e de = dualDiv aggr (sumS (Map.elems counts))
        in if n <= 0 || V.sum (V.map (\x -> x * x) de) < 1e-12
             then ((params V.!) <$> knights, e)
             else go (n - 1) (V.zipWith (\p dp -> clamp (0, 1) (p + lr * dp)) params de)
  in go steps (V.replicate (Map.size knights) 0.5)

-- | Gradient ascent over the Knightian variables to maximize P(event).
optimizeProbability :: Ord a
                    => Imp g a
                    -> (a -> Bool)
                    -> Int              -- ^ maximum steps
                    -> Double           -- ^ learning rate
                    -> (Map String Double, Double)
optimizeProbability prog predicate steps lr =
  optimizeExpectation prog (bool 0 1 . predicate) steps lr
