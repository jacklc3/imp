-- | Approximate credal inference via one-pass interval WMC.  Bounds are
--   sound outer approximations: they always contain the exact bounds.
module Imp.Inference.Approx
  ( marginalApprox
  , intervalProbabilityApprox
  , intervalExpectationApprox
  ) where

import Control.Monad.State.Strict (runState)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.BDD.Builder (bddAny)
import Imp.BDD.Compile (compile)
import Imp.BDD.WMC (Weight(..), wmc, wmcBatch)
import Imp.DSL (Imp)
import Imp.Semiring

-- | Flips get a point interval, Knights the full unit interval.
intervalWeights :: Weight -> (IntervalS, IntervalS)
intervalWeights w = case w of
  Prob p   -> (IntervalS (1 - p) (1 - p), IntervalS p p)
  Knight _ -> (IntervalS 0 1, IntervalS 0 1)

-- | Approximate per-value marginal bounds via Interval WMC.
marginalApprox :: Ord a => Imp g a -> Map a (Double, Double)
marginalApprox prog =
  let (mgr, weights, _, events) = compile prog
  in (\(IntervalS lo hi) -> (lo, hi)) <$> wmcBatch intervalWeights mgr weights events

-- | Approximate interval probability via Interval WMC.
intervalProbabilityApprox :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilityApprox prog predicate =
  let (mgr, weights, _, events) = compile prog
      predEvents = Map.elems (Map.filterWithKey (\v _ -> predicate v) events)
      (event, mgr') = runState (bddAny predEvents) mgr
      IntervalS lo hi = wmc intervalWeights mgr' weights event
  in (lo, hi)

-- | Approximate lower and upper expectations via Interval WMC.
--   Computes per-value probability bounds via IntervalS WMC, then
--   combines them with sign-aware interval arithmetic.
intervalExpectationApprox :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationApprox prog score =
  let contributions = [ let s = score v
                        in if s >= 0 then (s * lo, s * hi) else (s * hi, s * lo)
                       | (v, (lo, hi)) <- Map.toList (marginalApprox prog) ]
  in (sum (map fst contributions), sum (map snd contributions))
