-- | Exact credal inference by a bottom-up sweep of the joint ADD.  One pass is
--   exact when every Knightian variable has width 1 (see 'knightWidths'); wider
--   variables are branched on, and conditioning uses Dinkelbach iteration.
--
--   Throws an error if the evidence is unsatisfiable, i.e. the credal set is empty.
module Imp.Inference.Sweep
  ( SweepStats(..)
  , SweepResult(..)
  , sweepExpectation
  , intervalExpectationSweep
  , intervalProbabilitySweep
  ) where

import Control.Monad.State.Strict
import Data.Bool (bool)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.List as L
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)

import Imp.Diagram
import Imp.Diagram.Builder (ADDManager, nodeTable, reachable)
import Imp.Diagram.Compile (Compiled(..), compile, knightWidths)
import Imp.Diagram.WMC (Weight(..))
import Imp.DSL (Imp)

-- | Statistics from a sweep run.
data SweepStats = SweepStats
  { statWidths   :: Map String Int  -- ^ node count per Knightian variable
  , statWide     :: [String]        -- ^ variables wider than 1
  , statExplored :: Int             -- ^ number of sweeps performed
  } deriving stock (Show, Eq)

-- | Exact bounds, the corners achieving them, and sweep statistics.
data SweepResult = SweepResult
  { sweepBounds  :: (Double, Double)
  , sweepCorners :: (Map String Bool, Map String Bool)
  , sweepStats   :: SweepStats
  } deriving stock (Show)

-- | Counts the sweeps performed.
type SweepM = State Int

-- | Exact lower and upper expectation of a real-valued function, by sweep.
intervalExpectationSweep :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationSweep prog = sweepBounds . sweepExpectation prog

-- | Exact lower and upper probability of an event, by sweep.
intervalProbabilitySweep :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilitySweep prog predicate =
  intervalExpectationSweep prog (bool 0 1 . predicate)

-- | Exact expectation bounds with their achieving corners and statistics.
sweepExpectation :: Ord a => Imp g a -> (a -> Double) -> SweepResult
sweepExpectation prog score =
  let c = compile prog
      scoreIdx = toRational . score . (cOutcomes c Map.!)
      run = do
        ev <- evidence c
        lower <- optimizeRatio False c scoreIdx ev
        upper <- optimizeRatio True  c scoreIdx ev
        return (lower, upper)
      (((lo, vLo), (hi, vHi)), explored) = runState run 0
      corner v = (\vl -> IntMap.findWithDefault False (unVarLabel vl) v)
                   <$> cKnights c
      widths = knightWidths c
  in SweepResult
       { sweepBounds  = (fromRational lo, fromRational hi)
       , sweepCorners = (corner vLo, corner vHi)
       , sweepStats   = SweepStats
           { statWidths   = widths
           , statWide     = Map.keys (Map.filter (> 1) widths)
           , statExplored = explored
           }
       }

-- ---------------------------------------------------------------------------
-- Conditioning: Dinkelbach iteration
-- ---------------------------------------------------------------------------

-- | The evidence analysis shared by both bounds.
data Evidence = Unconditioned | Infeasible | FeasibleFrom !(IntMap Bool)

-- | Terminal weights for the evidence probability D.
dLabel :: Terminal -> Rational
dLabel t = case t of Outcome _ -> 1; Reject -> 0

-- | Classify the evidence, trying a bounding sweep for a feasible corner first.
evidence :: Compiled a -> SweepM Evidence
evidence c
  | not (hasReject c) = return Unconditioned
  | otherwise = do
      (Approx dv de, v, _) <- boundSweep True c dLabel IntMap.empty
      if dv + de <= 0 then return Infeasible
      else if valueAt c dLabel v > 0 then return (FeasibleFrom v)
      else do
        (dMax, dCorner) <- optimizeCorner True c dLabel
        return (if dMax == 0 then Infeasible else FeasibleFrom dCorner)

-- | Extreme of E[score | evidence] over the corners, by Dinkelbach iteration
--   on N - lambda * D.
optimizeRatio :: Bool -> Compiled a -> (Int -> Rational) -> Evidence
              -> SweepM (Rational, IntMap Bool)
optimizeRatio isMax c score ev = case ev of
  Unconditioned  -> optimizeCorner isMax c nLabel
  Infeasible     -> error "No feasible probabilities"
  FeasibleFrom v -> loop (ratioAt v) v
  where
    nLabel t = case t of Outcome i -> score i; Reject -> 0

    ratioAt v =
      let n = valueAt c nLabel v
          d = valueAt c dLabel v
      in if d == 0 then error "optimizeRatio: zero-evidence corner" else n / d

    loop lam best = do
      (f, v) <- optimizeCorner isMax c (\t -> nLabel t - lam * dLabel t)
      let done = if isMax then f <= 0 else f >= 0
      if done then return (lam, best) else loop (ratioAt v) v

-- | Whether any path reaches the 'Reject' terminal.
hasReject :: Compiled a -> Bool
hasReject c =
  cRoot c == ADDTerm Reject ||
  any (\(ADDNode _ lo hi) -> lo == ADDTerm Reject || hi == ADDTerm Reject)
      (reachable (cManager c) (cRoot c))

-- ---------------------------------------------------------------------------
-- Corner optimisation: exact sweep plus branch and bound
-- ---------------------------------------------------------------------------

-- | Exact optimum of the labelled expectation over all corners, with an achieving
--   corner, by branch and bound on wide variables with certified pruning.
optimizeCorner :: Bool -> Compiled a -> (Terminal -> Rational)
               -> SweepM (Rational, IntMap Bool)
optimizeCorner isMax c label = do
    best <- go IntMap.empty Nothing
    case best of
      Just result -> return result
      Nothing     -> error "optimizeCorner: empty search"
  where
    better new old = if isMax then new > old else new < old

    prunable _ Nothing = False
    prunable (Approx v e) (Just (bv, _)) =
      let cert = if isMax then v + e else v - e
      in not (isNaN cert) && not (isInfinite cert) &&
         (if isMax then toRational cert <= bv else toRational cert >= bv)

    go fixed best = do
      (bnd, corner0, wide) <- boundSweep isMax c label fixed
      if prunable bnd best
        then return best
        else case wide of
          [] -> do
            (val, corner, _) <- relaxedSweep isMax c label fixed
            case best of
              Just (bv, _) | not (better val bv) -> return best
              _ -> return (Just (val, corner))
          _ -> do
            let h = fst (L.maximumBy (comparing snd) wide)
                b = IntMap.findWithDefault True h corner0
            best1 <- go (IntMap.insert h b fixed) best
            go (IntMap.insert h (not b) fixed) best1

-- | One exact sweep under a partial assignment: its value, a corner, and the
--   wide variables still free.
relaxedSweep :: Bool -> Compiled a -> (Terminal -> Rational) -> IntMap Bool
             -> SweepM (Rational, IntMap Bool, [(Int, Int)])
relaxedSweep isMax c label fixed = do
  modify' (+ 1)
  let mgr = cManager c
      (val, values) = sweep exactArith isMax c mgr fixed label (cRoot c)
      corner = IntMap.union fixed
                 (sweepCorner isMax c mgr fixed label values (cRoot c))
  return (val, corner, wideVars c mgr fixed values)

-- | As 'relaxedSweep', in certified double precision.
boundSweep :: Bool -> Compiled a -> (Terminal -> Rational) -> IntMap Bool
           -> SweepM (Approx, IntMap Bool, [(Int, Int)])
boundSweep isMax c label fixed = do
  modify' (+ 1)
  let mgr = cManager c
      (val, values) = sweep certifiedArith isMax c mgr fixed label (cRoot c)
      centrals = IntMap.map (\(Approx v _) -> v) values
      corner = IntMap.union fixed
                 (sweepCorner isMax c mgr fixed (fromRational . label) centrals
                              (cRoot c))
  return (val, corner, wideVars c mgr fixed values)

-- | Free Knightian variables on more than one visited node, with their widths.
wideVars :: Compiled a -> ADDManager -> IntMap Bool -> IntMap n -> [(Int, Int)]
wideVars c mgr fixed values =
  IntMap.toList (IntMap.filterWithKey (\v w -> w > 1 && notFixed v) counts)
  where
    notFixed v = not (IntMap.member v fixed)
    counts = L.foldl' step IntMap.empty (IntMap.keys values)
    step acc nid =
      let v = unVarLabel (addVar (nodeTable mgr IntMap.! nid))
      in case cWeights c IntMap.! v of
           Knight _ -> IntMap.insertWith (+) v 1 acc
           Prob _   -> acc

-- | The arithmetic a sweep runs in.
data SweepArith n = SweepArith
  { fromLabel :: Rational -> n
  , affine    :: Double -> n -> n -> n  -- ^ @p * hi + (1 - p) * lo@
  , choose    :: Bool -> n -> n -> n    -- ^ max (or min) for a free variable
  }

exactArith :: SweepArith Rational
exactArith = SweepArith
  { fromLabel = id
  , affine    = \p hi lo -> let q = toRational p in q * hi + (1 - q) * lo
  , choose    = \isMax hi lo -> if isMax then max hi lo else min hi lo
  }

certifiedArith :: SweepArith Approx
certifiedArith = SweepArith
  { fromLabel = aRational
  , affine    = aAffine
  , choose    = aChoose
  }

-- | A double with a certified absolute error radius.
data Approx = Approx !Double !Double

-- | Per-operation rounding slack, well above the IEEE unit roundoff.
slack :: Double -> Double
slack v = abs v * 1e-15 + 1e-300

aRational :: Rational -> Approx
aRational r = let v = fromRational r in Approx v (slack v)

-- | Only the products and the sum round, as the probability is an exact 'Double'.
aAffine :: Double -> Approx -> Approx -> Approx
aAffine p (Approx hv he) (Approx lv le) =
  let v = p * hv + (1 - p) * lv
  in Approx v (p * he + (1 - p) * le + slack hv + slack lv + slack v)

-- | Keep the larger error, in case rounding flipped the comparison.
aChoose :: Bool -> Approx -> Approx -> Approx
aChoose isMax (Approx a e) (Approx b f) =
  Approx (if isMax then max a b else min a b) (max e f)

-- | Bottom-up values of the nodes reachable under an assignment, with free
--   Knightian variables taking the local optimum.
sweep :: SweepArith n -> Bool -> Compiled a -> ADDManager -> IntMap Bool
      -> (Terminal -> Rational) -> ADD -> (n, IntMap n)
sweep arith isMax c mgr assign label root = runState (go root) IntMap.empty
  where
    go (ADDTerm t) = return (fromLabel arith (label t))
    go (ADDRef (NodeId n)) = do
      cached <- gets (IntMap.lookup n)
      case cached of
        Just val -> return val
        Nothing  -> do
          let ADDNode v lo hi = nodeTable mgr IntMap.! n
          val <- case cWeights c IntMap.! unVarLabel v of
            Prob p -> do
              loV <- go lo
              hiV <- go hi
              return (affine arith p hiV loV)
            Knight _ -> case IntMap.lookup (unVarLabel v) assign of
              Just b  -> go (if b then hi else lo)
              Nothing -> do
                loV <- go lo
                hiV <- go hi
                return (choose arith isMax hiV loV)
          modify' (IntMap.insert n val)
          return val

-- | A corner consistent with a sweep's local choices, reusing a variable's first
--   choice when it is met again.
sweepCorner :: Ord n => Bool -> Compiled a -> ADDManager -> IntMap Bool -> (Terminal -> n)
            -> IntMap n -> ADD -> IntMap Bool
sweepCorner isMax c mgr assign label values root =
  snd (go (IntSet.empty, IntMap.empty) root)
  where
    valueOf (ADDTerm t)         = label t
    valueOf (ADDRef (NodeId n)) = values IntMap.! n
    go acc (ADDTerm _) = acc
    go acc@(seen, corner) (ADDRef (NodeId n))
      | IntSet.member n seen = acc
      | otherwise =
          let acc' = (IntSet.insert n seen, corner)
              ADDNode v lo hi = nodeTable mgr IntMap.! n
          in case cWeights c IntMap.! unVarLabel v of
               Prob _ -> go (go acc' lo) hi
               Knight _ ->
                 let key = unVarLabel v
                     b | Just fixed <- IntMap.lookup key assign = fixed
                       | Just made  <- IntMap.lookup key corner = made
                       | isMax     = valueOf hi >= valueOf lo
                       | otherwise = valueOf hi <= valueOf lo
                 in go (IntSet.insert n seen, IntMap.insert key b corner)
                       (if b then hi else lo)

-- | The labelled expectation at a corner, which must assign every reachable variable.
valueAt :: Compiled a -> (Terminal -> Rational) -> IntMap Bool -> Rational
valueAt c label assign = evalState (go (cRoot c)) IntMap.empty
  where
    mgr = cManager c
    go (ADDTerm t) = return (label t)
    go (ADDRef (NodeId n)) = do
      cached <- gets (IntMap.lookup n)
      case cached of
        Just val -> return val
        Nothing  -> do
          let ADDNode v lo hi = nodeTable mgr IntMap.! n
          val <- case cWeights c IntMap.! unVarLabel v of
            Prob p -> do
              loV <- go lo
              hiV <- go hi
              let q = toRational p
              return (q * hiV + (1 - q) * loV)
            Knight _ -> case IntMap.lookup (unVarLabel v) assign of
              Just b  -> go (if b then hi else lo)
              Nothing -> error "valueAt: corner misses a reachable variable"
          modify' (IntMap.insert n val)
          return val
