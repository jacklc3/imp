module Imp.Inference
  ( preciseMarginal
  , intervalProbability
  , intervalExpectation
  , intervalExpectationApprox
  , intervalProbabilityApprox
  , marginal
  , marginalApprox
  , credalVertices
  ) where

import Control.Monad (foldM)
import Control.Monad.State.Strict (StateT, evalStateT, get, lift, modify', runState)
import Data.Bool (bool)
import Data.Functor.Compose (Compose(..))
import Data.List (transpose)
import Data.Maybe (mapMaybe)
import qualified Data.Map.Strict as Map

import Imp.BDD
import Imp.BDD.Builder
import Imp.BDD.Compile
import Imp.BDD.WMC
import Imp.DSL (Imp)
import Imp.Semiring

-- ---------------------------------------------------------------------------
-- Knightian valuation enumeration
-- ---------------------------------------------------------------------------

-- | Cache for partial-valuation conditioning: maps @(bdd, var, val)@ to
--   the conditioned BDD.
type CondCache = Map.Map (BDD, VarLabel, Bool) BDD

cachedCond :: BDD -> (VarLabel, Bool) -> StateT CondCache BDDM BDD
cachedCond g (vl, b) = do
  cc <- get
  case Map.lookup (g, vl, b) cc of
    Just r -> return r
    Nothing -> do
      r <- lift (bddRestrict g vl b)
      modify' (Map.insert (g, vl, b) r)
      return r

-- | Flips get Bernoulli branch pair. Knights have been conditioned away.
probWeights :: Weight -> (RealS, RealS)
probWeights w = case w of
  Prob p   -> (RealS (1 - p), RealS p)
  Knight _ -> error "probWeights: Knights should have been conditioned away"

-- | Enumerate all feasible distributions in the credal set.  Conditions
--   every value's BDD under every valuation first, then counts the
--   whole batch under one shared memo.
enumerateDistributions :: Ord a => Compiled a -> [[(a, Double)]]
enumerateDistributions (mgr, weights, knights, worlds) =
  let valuations = sequence [[(vl, False), (vl, True)] | vl <- Map.elems knights]
      condition kv = mapM (traverse (\bdd -> foldM cachedCond bdd kv)) worlds
      (worlds', mgr') =
        runState (evalStateT (mapM condition valuations) Map.empty) mgr
      counted = wmcBatch probWeights mgr' weights (Compose worlds')
      normalize row =
        let !total = sum [getReal m | (_, m) <- row]
        in if total > 0 then Just [(v, getReal m / total) | (v, m) <- row] else Nothing
  in mapMaybe normalize (getCompose counted)

-- | Compute the min and max of a non-empty list in a single strict pass.
bounds :: Ord a => [a] -> (a, a)
bounds []     = error "No feasible probabilities"
bounds (x:xs) = foldl' step (x, x) xs
  where step (!mn, !mx) y = (min mn y, max mx y)

-- ---------------------------------------------------------------------------
-- Exact inference via Knightian valuation enumeration
-- ---------------------------------------------------------------------------

-- | Precise marginal distribution. Only for programs with no Knightian choices.
preciseMarginal :: Ord a => Imp '[] a -> [(a, Double)]
preciseMarginal prog =
  let (mgr, weights, _, worlds) = compile prog
      masses = [ (v, getReal m) | (v, m) <- wmcBatch probWeights mgr weights worlds ]
      total  = sum (map snd masses)
  in  [ (v, p / total) | (v, p) <- masses, p > 0 ]

-- | Compute the vertices of the credal set, one distribution per
--   feasible Knightian valuation.  The extreme points are a subset
--   of these.
credalVertices :: Ord a => Imp g a -> [[(a, Double)]]
credalVertices = enumerateDistributions . compile

-- | Lower and upper probability of an event.
intervalProbability :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbability prog predicate = intervalExpectation prog (bool 0 1 . predicate)

-- | Lower and upper expectations of a real-valued function.
intervalExpectation :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectation prog score =
  bounds [ sum [score v * p | (v, p) <- d]
         | d <- enumerateDistributions (compile prog) ]

-- | Exact per-value marginal bounds.
marginal :: Ord a => Imp g a -> [(a, Double, Double)]
marginal prog =
  [ (v, lo, hi)
  | col@((v, _) : _) <- transpose (enumerateDistributions (compile prog))
  , let (lo, hi) = bounds (map snd col) ]

-- ---------------------------------------------------------------------------
-- Approximate inference via plain IntervalS WMC
-- ---------------------------------------------------------------------------

intervalWeights :: Weight -> (IntervalS, IntervalS)
intervalWeights w = case w of
  Prob p   -> (IntervalS (1 - p) (1 - p), IntervalS p p)
  Knight _ -> (IntervalS 0 1, IntervalS 0 1)

-- | Approximate per-value marginal bounds via Interval WMC.
marginalApprox :: Ord a => Imp g a -> [(a, Double, Double)]
marginalApprox prog =
  let (mgr, weights, _, worlds) = compile prog
  in [ (v, lo, hi) | (v, IntervalS lo hi) <- wmcBatch intervalWeights mgr weights worlds ]

-- | Approximate interval probability via Interval WMC.
intervalProbabilityApprox :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilityApprox prog predicate =
  let (mgr, weights, _, worlds) = compile prog
      (event, mgr') = eventBDD predicate worlds mgr
      IntervalS lo hi = wmc intervalWeights mgr' weights event
  in (lo, hi)

-- | Approximate lower and upper expectations via Interval WMC.
--   Computes per-value probability bounds via IntervalS WMC, then
--   combines them with sign-aware interval arithmetic.
intervalExpectationApprox :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationApprox prog score =
  let contributions = [ let s = score v
                        in if s >= 0 then (s * lo, s * hi) else (s * hi, s * lo)
                       | (v, lo, hi) <- marginalApprox prog ]
  in (sum (map fst contributions), sum (map snd contributions))
