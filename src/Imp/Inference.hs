module Imp.Inference
  ( preciseMarginal
  , intervalProbability
  , intervalExpectation
  , intervalExpectationApprox
  , intervalProbabilityApprox
  , marginal
  , marginalApprox
  , marginalSymbolic
  , intervalProbabilitySymbolic
  , intervalExpectationSymbolic
  , credalVertices
  , credalOptimizeExpectation
  , credalOptimizeProbability
  ) where

import Control.Monad (foldM)
import Control.Monad.State.Strict (StateT, evalStateT, get, lift, modify')
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map

import Imp.BDD
import Imp.BDD.Builder
import Imp.BDD.Compile
import Imp.BDD.WMC

import Imp.DSL (Imp)
import Imp.Inference.Optimize (credalOptimizeExpectation, credalOptimizeProbability)
import Imp.Inference.Symbolic
  ( marginalSymbolic
  , intervalProbabilitySymbolic
  , intervalExpectationSymbolic
  )
import Imp.Semiring

-- ---------------------------------------------------------------------------
-- Knightian valuation enumeration
-- ---------------------------------------------------------------------------

-- | Generate all Boolean valuations for a list of variables.
allValuations :: [VarLabel] -> [[(VarLabel, Bool)]]
allValuations vs = sequence [[(v, False), (v, True)] | v <- vs]

-- | Cache for partial-valuation conditioning: maps @(bdd, var, val)@ to
--   the conditioned BDD.  Shared across all valuations during enumeration
--   so that sibling valuations reuse prefix work.
type CondCache = Map.Map (BDD, VarLabel, Bool) BDD

-- | Cached single-step conditioning that operates within the combined
--   conditioning-cache / WMC-memo StateT stack used by enumeration.
cachedCond :: BDD -> VarLabel -> Bool
           -> StateT CondCache (StateT (Map.Map BDD RealS) BDDM) BDD
cachedCond g vl b = do
  cc <- get
  case Map.lookup (g, vl, b) cc of
    Just r -> return r
    Nothing -> do
      r <- lift (lift (bddRestrict g vl b))
      modify' (Map.insert (g, vl, b) r)
      return r

-- | Enumerate all feasible distributions in the credal set.
--   For each Knightian valuation, computes the renormalized distribution
--   over return values. Valuations with zero total mass (infeasible under
--   conditioning) are discarded.
enumerateDistributions :: Ord a => Compiled a -> [[(a, Double)]]
enumerateDistributions c =
  let kvars          = map snd (cKnightVars c)
      valuations     = allValuations kvars
      vals           = cVals c
      guardsPerVal   = [worldsFor c v | v <- vals]
      chunkSizes     = map length guardsPerVal
      flatGuards     = concat guardsPerVal
      weights        = cProbWeights c

      evalOne kv = do
        condGuards <- mapM (\g -> foldM (\acc (vl, b) -> cachedCond acc vl b) g kv)
                           flatGuards
        wmcs       <- mapM (lift . wmcM weights) condGuards
        let grouped    = chunksOf chunkSizes wmcs
            perVal     = zipWith (\v ws -> (v, sumReals ws)) vals grouped
            !totalMass = sum (map snd perVal)
        return $
          if totalMass > 0
            then Just [(v, p / totalMass) | (v, p) <- perVal]
            else Nothing

      sumReals = foldl' (\acc (RealS x) -> acc + x) 0

      action   = evalStateT
                   (evalStateT (mapM evalOne valuations) Map.empty)
                   Map.empty
      (results, _) = runBDDM action (cMgr c)
  in [d | Just d <- results]

-- | Distributions in the credal set, with a clear error when conditioning
--   makes every Knightian valuation infeasible.
feasibleDistributions :: Ord a => Compiled a -> [[(a, Double)]]
feasibleDistributions c =
  case enumerateDistributions c of
    [] -> error "Imp.Inference: credal set is empty"
    ds -> ds

-- | Compute the min and max of a non-empty list in a single strict pass.
minMax :: Ord a => [a] -> (a, a)
minMax []     = error "minMax: empty list"
minMax (x:xs) = foldl' step (x, x) xs
  where step (!mn, !mx) y = (min mn y, max mx y)

-- ---------------------------------------------------------------------------
-- Precise (no Knightian uncertainty)
-- ---------------------------------------------------------------------------

-- | Precise marginal distribution. Only for programs with no Knightian choices.
--   Renormalizes after conditioning (observe).
preciseMarginal :: Ord a => Imp '[] a -> [(a, Double)]
preciseMarginal prog =
  let c          = compileFor prog
      worlds     = cWorlds c
      -- Share one WMC memo across all world guards (they often share
      -- sub-structure thanks to hash-consing).
      probs      = wmcBatch (cMgr c) (cProbWeights c) (map snd worlds)
      accumulated = Map.fromListWith (+)
        [ (val, getReal p) | ((val, _), p) <- zip worlds probs ]
      totalMass  = sum (Map.elems accumulated)
  in  [ (v, p / totalMass) | (v, p) <- Map.toList accumulated, p > 0 ]

-- ---------------------------------------------------------------------------
-- Exact inference via Knightian valuation enumeration
-- ---------------------------------------------------------------------------

-- | Lower and upper probability of an event.
--   Enumerates all 2^|g| Knightian valuations; for each, computes the
--   conditional probability P(event | valuation) with renormalization.
--   Valuations with zero total mass (infeasible under conditioning) are
--   discarded.
intervalProbability :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbability prog predicate =
  minMax [ sum [p | (v, p) <- d, predicate v]
         | d <- feasibleDistributions (compileFor prog) ]

-- | Lower and upper expectations of a real-valued function.
--   @intervalExpectation prog score@ returns @(E_lower[score], E_upper[score])@
--   where the bounds are over all distributions in the credal set.
intervalExpectation :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectation prog score =
  minMax [ sum [score v * p | (v, p) <- d]
         | d <- feasibleDistributions (compileFor prog) ]

-- | Exact per-value marginal bounds via enumeration.
--   For each return value, computes the minimum and maximum probability
--   across all Knightian valuations (with renormalization).
marginal :: Ord a => Imp g a -> [(a, Double, Double)]
marginal prog =
  let c     = compileFor prog
      dists = feasibleDistributions c
  in  [ let (lo, hi) = minMax (map (fromMaybe 0 . lookup v) dists)
        in (v, lo, hi)
      | v <- cVals c
      ]

-- ---------------------------------------------------------------------------
-- Approximate inference via plain IntervalS WMC
-- ---------------------------------------------------------------------------

-- | Build 'WMCWeights' with 'IntervalS' weights for approximate inference.
--   Probabilistic variables get point intervals (exact weights);
--   Knightian variables get full @[0, 1]@ uncertainty.
buildApproxWeights :: Compiled a -> WMCWeights IntervalS
buildApproxWeights = buildWeights
  (\(RealS lo, RealS hi) -> (IntervalS lo lo, IntervalS hi hi))
  (\_ -> (IntervalS 0 1, IntervalS 0 1))

-- | Approximate per-value marginal bounds via IntervalS WMC.
--   Sound outer approximation: guaranteed to contain the true bounds,
--   but may be wider than exact enumeration ('marginal').
marginalApprox :: Ord a => Imp g a -> [(a, Double, Double)]
marginalApprox prog =
  let c        = compileFor prog
      bweights = buildApproxWeights c
      vals     = cVals c
      -- Build all per-value combined-BDDs in one BDDM session so the
      -- manager's caches are shared, then WMC them all under a shared memo.
      (combinedBDDs, mgr') =
        runBDDM (mapM (bddAny . worldsFor c) vals) (cMgr c)
      results = wmcBatch mgr' bweights combinedBDDs
  in zipWith (\v (IntervalS lo hi) -> (v, lo, hi)) vals results

-- | Approximate interval probability via IntervalS WMC.
--   Sound outer approximation: guaranteed to contain the true bounds.
intervalProbabilityApprox :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilityApprox prog predicate =
  let c           = compileFor prog
      bweights    = buildApproxWeights c
      eventGuards = concatMap (worldsFor c) (filter predicate (cVals c))
      (combinedBDD, mgr') = runBDDM (bddAny eventGuards) (cMgr c)
      IntervalS lo hi = wmc mgr' bweights combinedBDD
  in (lo, hi)

-- | Approximate lower and upper expectations via IntervalS WMC.
--   Computes per-value probability bounds using the interval-valued WMC,
--   then combines them with sign-aware interval arithmetic.
intervalExpectationApprox :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationApprox prog score =
  let contributions = [ let s = score v
                        in if s >= 0
                           then (s * lo, s * hi)
                           else (s * hi, s * lo)
                       | (v, lo, hi) <- marginalApprox prog ]
  in (sum (map fst contributions), sum (map snd contributions))

-- ---------------------------------------------------------------------------
-- Credal set geometry
-- ---------------------------------------------------------------------------

-- | Compute the extreme points (vertices) of the credal set.
--   Returns one distribution per feasible Knightian valuation.
--   Each distribution is a list of (value, probability) pairs.
--   Renormalizes after conditioning (observe).
--   Valuations with zero total mass (infeasible under conditioning) are
--   discarded.
credalVertices :: Ord a => Imp g a -> [[(a, Double)]]
credalVertices = enumerateDistributions . compileFor
