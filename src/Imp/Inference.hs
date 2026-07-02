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
  , credalHull
  , credalOptimizeExpectation
  , credalOptimizeProbability
  ) where

import Control.Monad (foldM)
import Control.Monad.State.Strict (StateT, evalStateT, get, lift, modify')
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map

import Imp.BDD
import Imp.BDD.Builder
import Imp.BDD.Compile
import Imp.BDD.WMC

import Imp.ConvexHull (convexHull2D, convexHullND)
import Imp.DSL (Imp)
import Imp.Inference.Optimize (credalOptimizeExpectation, credalOptimizeProbability)
import Imp.Inference.Symbolic
  ( marginalSymbolic
  , intervalProbabilitySymbolic
  , intervalExpectationSymbolic
  )
import Imp.Semiring

-- ---------------------------------------------------------------------------
-- Common compilation result
-- ---------------------------------------------------------------------------

-- | Pre-compiled program with all fields needed for inference.
data Compiled a = Compiled
  { cWorlds       :: [World a]
  , cMgr          :: BDDManager
  , cParams       :: WMCParams RealS
  , cKnightVars   :: [(String, VarLabel)]
  , cProbVars     :: [VarLabel]
  , cVals         :: [a]
  , cWorldsByVal  :: Map.Map a [BDD]
  }

-- | Compile an Imp program and extract the fields needed for inference.
compileFor :: Ord a => Imp g a -> Compiled a
compileFor prog =
  let (worlds, st) = compile prog
      byVal = Map.fromListWith (++) [(v, [g]) | (v, g) <- worlds]
  in Compiled
    { cWorlds       = worlds
    , cMgr          = csMgr st
    , cParams       = csWeights st
    , cKnightVars   = csKnightVars st
    , cProbVars     = csProbVars st
    , cVals         = Map.keys byVal
    , cWorldsByVal  = byVal
    }

-- | Look up the guard BDDs for a given return value (empty list if absent).
worldsFor :: Ord a => Compiled a -> a -> [BDD]
worldsFor c v = Map.findWithDefault [] v (cWorldsByVal c)

-- ---------------------------------------------------------------------------
-- Knightian valuation enumeration
-- ---------------------------------------------------------------------------

-- | Generate all Boolean valuations for a list of variables.
allValuations :: [VarLabel] -> [[(VarLabel, Bool)]]
allValuations vs = sequence [[(v, False), (v, True)] | v <- vs]

-- | Split a flat list back into chunks of the given sizes.
chunksOf :: [Int] -> [a] -> [[a]]
chunksOf []     _  = []
chunksOf (n:ns) xs = let (h, t) = splitAt n xs in h : chunksOf ns t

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
      r <- lift (lift (bddCondition g vl b))
      modify' (Map.insert (g, vl, b) r)
      return r

-- | Enumerate all feasible distributions in the credal set.
--   For each Knightian valuation, computes the renormalized distribution
--   over return values. Valuations with zero total mass (infeasible under
--   conditioning) are discarded.
--
--   Optimised so that:
--     * The BDD manager (with its ITE and unique-table caches) is threaded
--       across all valuations so hash-consing is maximally shared.
--     * A conditioning cache is kept across all valuations keyed on
--       @(BDD, var, val)@ — since sibling valuations share prefixes, this
--       turns full-valuation conditioning into a DAG traversal.
--     * A single WMC memo table is shared across all valuations — because
--       conditioned BDDs over the probabilistic variables are hash-consed,
--       their sub-structure is frequently shared across valuations.
--     * Worlds are pre-indexed by return value to avoid a linear scan.
enumerateDistributions :: Ord a => Compiled a -> [[(a, Double)]]
enumerateDistributions c =
  let kvars          = map snd (cKnightVars c)
      valuations     = allValuations kvars
      vals           = cVals c
      guardsPerVal   = [worldsFor c v | v <- vals]
      chunkSizes     = map length guardsPerVal
      flatGuards     = concat guardsPerVal
      params         = cParams c

      evalOne kv = do
        condGuards <- mapM (\g -> foldM (\acc (vl, b) -> cachedCond acc vl b) g kv)
                           flatGuards
        wmcs       <- mapM (lift . wmcM params) condGuards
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

-- | Compute the min and max of a non-empty list in a single strict pass.
bounds :: Ord a => [a] -> (a, a)
bounds []     = error "bounds: empty list"
bounds (x:xs) = foldl' step (x, x) xs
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
      probs      = wmcBatch (cMgr c) (cParams c) (map snd worlds)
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
  bounds [ sum [p | (v, p) <- d, predicate v]
         | d <- enumerateDistributions (compileFor prog) ]

-- | Lower and upper expectations of a real-valued function.
--   @intervalExpectation prog score@ returns @(E_lower[score], E_upper[score])@
--   where the bounds are over all distributions in the credal set.
--
--   Enumerates all 2^|g| Knightian valuations; for each, computes
--   E[score | valuation] with renormalization.
--   Valuations with zero total mass (infeasible under conditioning) are
--   discarded.
intervalExpectation :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectation prog score =
  bounds [ sum [score v * p | (v, p) <- d]
         | d <- enumerateDistributions (compileFor prog) ]

-- | Exact per-value marginal bounds via enumeration.
--   For each return value, computes the minimum and maximum probability
--   across all Knightian valuations (with renormalization).
--   Valuations with zero total mass (infeasible under conditioning) are
--   discarded.
marginal :: Ord a => Imp g a -> [(a, Double, Double)]
marginal prog =
  let c    = compileFor prog
      dists = enumerateDistributions c
      lookupProb v d = case lookup v d of { Just p -> p; Nothing -> 0 }
  in  [ let (lo, hi) = bounds (map (lookupProb v) dists)
        in (v, lo, hi)
      | v <- cVals c
      ]

-- ---------------------------------------------------------------------------
-- Approximate inference via plain IntervalS WMC
-- ---------------------------------------------------------------------------

-- | Build 'WMCParams' with 'IntervalS' weights for approximate inference.
--   Probabilistic variables get point intervals (exact weights);
--   Knightian variables get full @[0, 1]@ uncertainty.
--
--   Sound outer approximation but potentially loose due to the dependency
--   problem: interval arithmetic cannot track that @w_lo + w_hi = 1@.
buildApproxParams :: Compiled a -> WMCParams IntervalS
buildApproxParams c =
  let realWeights = wmcWeights (cParams c)
      -- Probabilistic variables: lift point weights to point intervals
      probParams = foldl' (\wp vl ->
        let vid = varLabelId vl
        in case IntMap.lookup vid realWeights of
             Just (wLo, wHi) ->
               let RealS lo = wLo; RealS hi = wHi
               in setWeight vl (IntervalS lo lo, IntervalS hi hi) wp
             _ -> wp
        ) emptyParams (cProbVars c)
      -- Knightian variables: full [0, 1] uncertainty for both branches
  in foldl' (\wp (_, vl) ->
        setWeight vl (IntervalS 0 1, IntervalS 0 1) wp
        ) probParams (cKnightVars c)

-- | Approximate per-value marginal bounds via IntervalS WMC.
--   Sound outer approximation: guaranteed to contain the true bounds,
--   but may be wider than exact enumeration ('marginal').
--
--   Complexity: O(|values| × |BDD|) instead of O(2^|g| × |BDD|).
marginalApprox :: Ord a => Imp g a -> [(a, Double, Double)]
marginalApprox prog =
  let c       = compileFor prog
      bparams = buildApproxParams c
      vals    = cVals c
      -- Build all per-value combined-BDDs in one BDDM session so the
      -- manager's caches are shared, then WMC them all under a shared memo.
      (combinedBDDs, mgr') =
        runBDDM (mapM (bddOrAll . worldsFor c) vals) (cMgr c)
      results = wmcBatch mgr' bparams combinedBDDs
  in zipWith (\v (IntervalS lo hi) -> (v, lo, hi)) vals results

-- | Approximate interval probability via IntervalS WMC.
--   Sound outer approximation: guaranteed to contain the true bounds.
--
--   Complexity: O(|BDD|) instead of O(2^|g| × |BDD|).
intervalProbabilityApprox :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilityApprox prog predicate =
  let c           = compileFor prog
      bparams     = buildApproxParams c
      eventGuards = concatMap (worldsFor c) (filter predicate (cVals c))
      (combinedBDD, mgr') = runBDDM (bddOrAll eventGuards) (cMgr c)
      IntervalS lo hi = wmc mgr' bparams combinedBDD
  in (lo, hi)

-- | Approximate lower and upper expectations via IntervalS WMC.
--   Computes per-value probability bounds using the interval-valued WMC,
--   then combines them with sign-aware interval arithmetic.
--
--   Sound but potentially loose: the bounds are guaranteed to contain the
--   true expectation range, but may be wider than 'intervalExpectation'
--   because the adversary's choices are optimised per-value independently
--   rather than jointly across all return values.
--
--   Complexity: O(|values| × |BDD|) instead of O(2^|g| × |BDD|).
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

-- | Convex hull of the credal set.
--
--   Like 'credalVertices', but returns only the vertices of the convex
--   hull (discarding interior points that can be expressed as convex
--   combinations of other vertices).
--
--   Works for any number of return values:
--
--   * For exactly 3 return values (2-simplex), uses the fast 2D algorithm
--     and returns vertices in counterclockwise order.
--   * For any other number, uses the general LP-based vertex test.
--     Vertices are returned in input order (no geometric ordering).
credalHull :: Ord a => Imp g a -> [[(a, Double)]]
credalHull prog =
  let allVerts = credalVertices prog
  in case allVerts of
    []       -> []
    [v]      -> [v]
    (v0:_)   ->
      let nVals = length v0
      in if nVals == 3
         then credalHull2D allVerts v0
         else credalHullGen allVerts

-- | 2D specialisation: uses Andrew's monotone chain and returns
--   hull vertices in counterclockwise order on the 2-simplex.
credalHull2D :: [[(a, Double)]] -> [(a, Double)] -> [[(a, Double)]]
credalHull2D allVerts v0 =
  let vals = map fst v0
      toPoint dist = case map snd dist of
        (p1 : p2 : _) -> (p1, p2)
        _              -> error "credalHull2D: fewer than 3 return values"
      pts = map toPoint allVerts
      hullPts = convexHull2D pts
      findDist (px, py) =
        case filter (closeEnough (px, py) . toPoint) allVerts of
          (d:_) -> d
          []    -> let p3 = 1 - px - py
                   in zip vals [px, py, p3]
      closeEnough (x1, y1) (x2, y2) =
        abs (x1 - x2) < 1e-9 && abs (y1 - y2) < 1e-9
  in map findDist hullPts

-- | General N-D case: uses LP-based vertex test.
--   Vertices are returned in input order (no geometric ordering).
credalHullGen :: [[(a, Double)]] -> [[(a, Double)]]
credalHullGen allVerts =
  let toVec dist = map snd dist
      vecs = map toVec allVerts
      hullVecs = convexHullND vecs
      findDist hv =
        case filter (closeVec hv . toVec) allVerts of
          (d:_) -> d
          []    -> error "credalHullGen: hull vertex not found in input"
      closeVec xs ys = all (< 1e-9) (zipWith (\a b -> abs (a - b)) xs ys)
  in map findDist hullVecs
