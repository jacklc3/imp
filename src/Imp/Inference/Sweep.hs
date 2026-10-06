-- | Exact credal expectation bounds via a bottom-up sweep of the joint
--   diagram.
--
--   Probabilistic nodes combine child values with fixed non-negative
--   coefficients, so local optima compose; a Knightian node's value is
--   affine in its parameter, so its optimum sits at a corner.  When every
--   Knightian variable has width 1 (appears on a single node, see
--   'knightWidths') the local choices are globally consistent and one
--   O(|diagram|) pass is exact.  Wider variables are handled by depth-first
--   corner enumeration with relaxation pruning, which is exponential only
--   in the number of wide variables and stays exact.  Conditioning is
--   handled by Dinkelbach iteration over the same sweep.
--
--   Everything that reaches the result -- leaf values, ratios, the
--   Dinkelbach termination test -- is computed in 'Rational', so near-ties
--   cannot pick a suboptimal corner and the iteration terminates exactly.
--   Branch-and-bound pruning runs in double precision with a certified
--   error radius ('Approx'), which keeps the exact arithmetic off the
--   search interior, where its cost grows with value bit-length.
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

-- | Diagram statistics from a sweep run.
data SweepStats = SweepStats
  { statWidths   :: Map String Int  -- ^ node count per Knightian variable
  , statWide     :: [String]        -- ^ variables wider than 1: the
                                    --   branch-and-bound dimension
  , statExplored :: Int             -- ^ sweeps performed, across both bounds
                                    --   and every Dinkelbach iteration
  } deriving stock (Show, Eq)

-- | Exact bounds, the Knightian corners achieving them, and diagram
--   statistics.
data SweepResult = SweepResult
  { sweepBounds  :: (Double, Double)
  , sweepCorners :: (Map String Bool, Map String Bool)
  , sweepStats   :: SweepStats
  } deriving stock (Show)

-- | The diagram is never rebuilt during a run, so the only state is the
--   count of corner optimisations performed.
type SweepM = State Int

-- | Exact lower and upper expectation of a real-valued function over the
--   credal set, normalising per valuation under conditioning.
intervalExpectationSweep :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationSweep prog = sweepBounds . sweepExpectation prog

-- | Exact lower and upper probability of an event.
intervalProbabilitySweep :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilitySweep prog predicate =
  intervalExpectationSweep prog (bool 0 1 . predicate)

-- | Full sweep result: bounds, achieving corners, and statistics.
sweepExpectation :: Ord a => Imp g a -> (a -> Double) -> SweepResult
sweepExpectation prog score =
  let j = compile prog
      scoreIdx = toRational . score . (cOutcomes j Map.!)
      run = do
        ev <- evidence j
        lower <- optimizeRatio False j scoreIdx ev
        upper <- optimizeRatio True  j scoreIdx ev
        return (lower, upper)
      (((lo, vLo), (hi, vHi)), explored) = runState run 0
      corner v = (\vl -> IntMap.findWithDefault False (unVarLabel vl) v)
                   <$> cKnights j
      widths = knightWidths j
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

-- | What one run's evidence analysis found, shared by both bounds: the
--   diagram cannot reject at all, no corner has positive evidence
--   probability, or a corner that does and can start either Dinkelbach
--   iteration.
data Evidence = Unconditioned | Infeasible | FeasibleFrom !(IntMap Bool)

-- | The weight of a terminal in the evidence probability D.
dLabel :: Terminal -> Rational
dLabel t = case t of Outcome _ -> 1; Reject -> 0

-- | Any corner with positive evidence probability will do to start the
--   iteration, so try one bounding sweep before paying for the exact
--   maximum of D, which is only needed to rule feasibility out.
evidence :: Compiled a -> SweepM Evidence
evidence j
  | not (hasReject j) = return Unconditioned
  | otherwise = do
      (Approx dv de, v, _) <- boundSweep True j dLabel IntMap.empty
      case () of
        -- D is non-negative, so a certified upper bound of zero on its
        -- maximum rules out every corner.
        _ | dv + de <= 0         -> return Infeasible
          | valueAt j dLabel v > 0 -> return (FeasibleFrom v)
          | otherwise -> do
              (dMax, dCorner) <- optimizeCorner True j dLabel
              return (if dMax == 0 then Infeasible else FeasibleFrom dCorner)

-- | Extreme of E[score | evidence] over the Knightian corners.  The target
--   is the ratio N/D of expected score in evidence-consistent worlds to
--   evidence probability.  The ratio is not multilinear but N - lambda*D
--   is, so each iterate is one corner optimisation of the relabelled
--   diagram; F(lambda) = opt_v (N - lambda*D) is piecewise linear and
--   convex (for max), so this is Newton's method and terminates exactly.
optimizeRatio :: Bool -> Compiled a -> (Int -> Rational) -> Evidence
              -> SweepM (Rational, IntMap Bool)
optimizeRatio isMax j score ev = case ev of
  -- D = 1 at every corner, so the ratio is just N.
  Unconditioned  -> optimizeCorner isMax j nLabel
  Infeasible     -> error "No feasible probabilities"
  FeasibleFrom v -> loop (ratioAt v) v
  where
    nLabel t = case t of Outcome i -> score i; Reject -> 0

    ratioAt v =
      let n = valueAt j nLabel v
          d = valueAt j dLabel v
      in if d == 0
           then error "Imp.Inference.Sweep: ratio at a zero-evidence corner"
           else n / d

    -- lambda only relabels terminals; the diagram is never rebuilt.
    loop lam best = do
      (f, v) <- optimizeCorner isMax j (\t -> nLabel t - lam * dLabel t)
      -- Corners with zero evidence probability have N = D = 0 and score
      -- exactly 0, so an improving corner always has D > 0; ratioAt checks.
      if (if isMax then f <= 0 else f >= 0)
        then return (lam, best)
        else loop (ratioAt v) v

-- | Whether any path reaches the evidence-violating terminal.
hasReject :: Compiled a -> Bool
hasReject j =
  cRoot j == ADDTerm Reject ||
  any (\(ADDNode _ lo hi) -> lo == ADDTerm Reject || hi == ADDTerm Reject)
      (reachable (cManager j) (cRoot j))

-- ---------------------------------------------------------------------------
-- Corner optimisation: exact sweep plus branch and bound
-- ---------------------------------------------------------------------------

-- | Exact optimum of the labelled expectation over all Knightian corners,
--   with the achieving corner.  One sweep when every reachable Knightian
--   variable has width 1; otherwise the widest variable is fixed to each
--   corner in turn, best-first, pruning subtrees whose relaxation cannot
--   beat the incumbent.  Every incumbent is achieved by a real corner, so
--   pruning never loses the optimum.
--
--   The search interior runs on certified double precision: a subtree is
--   pruned only when its bound clears the incumbent by more than the error
--   radius, so a float can cost a wasted descent but never the optimum.
--   Only leaves pay for 'Rational'.
optimizeCorner :: Bool -> Compiled a -> (Terminal -> Rational)
               -> SweepM (Rational, IntMap Bool)
optimizeCorner isMax j label = do
    best <- go IntMap.empty Nothing
    case best of
      Just result -> return result
      Nothing     -> error "Imp.Inference.Sweep: empty search"  -- unreachable
  where
    better new old = if isMax then new > old else new < old

    -- A subtree that certifiably cannot improve on the incumbent.  A
    -- non-finite bound certifies nothing.
    prunable _ Nothing = False
    prunable (Approx v e) (Just (bv, _)) =
      let cert = if isMax then v + e else v - e
      in not (isNaN cert) && not (isInfinite cert) &&
         (if isMax then toRational cert <= bv else toRational cert >= bv)

    -- Fixing a variable extends the assignment rather than restricting the
    -- diagram: the sweep already follows an assignment, and only descending
    -- the chosen branch keeps the visited set to what the assignment can
    -- still reach.
    go fixed best = do
      (bnd, corner0, wide) <- boundSweep isMax j label fixed
      if prunable bnd best
        then return best
        else case wide of
          [] -> do
            -- Certificate holds under this assignment: one exact sweep
            -- gives the leaf value and its corner.
            (val, corner, _) <- relaxedSweep isMax j label fixed
            case best of
              Just (bv, _) | not (better val bv) -> return best
              _ -> return (Just (val, corner))
          _ -> do
            let h = fst (L.maximumBy (comparing snd) wide)
                b = IntMap.findWithDefault True h corner0
            best1 <- go (IntMap.insert h b fixed) best
            go (IntMap.insert h (not b) fixed) best1

-- | One exact sweep under a partial assignment: its value, a corner
--   consistent with its local choices, and the still-free variables that
--   make the value a mere bound rather than the optimum.
relaxedSweep :: Bool -> Compiled a -> (Terminal -> Rational) -> IntMap Bool
             -> SweepM (Rational, IntMap Bool, [(Int, Int)])
relaxedSweep isMax j label fixed = do
  modify' (+ 1)
  let mgr = cManager j
      (val, values) = sweep exactArith isMax j mgr fixed label (cRoot j)
      corner = IntMap.union fixed
                 (sweepCorner isMax j mgr fixed label values (cRoot j))
  return (val, corner, wideVars j mgr fixed values)

-- | The bounding counterpart of 'relaxedSweep', in certified double
--   precision: the value carries an error radius instead of being exact,
--   at a fraction of the 'Rational' cost.
boundSweep :: Bool -> Compiled a -> (Terminal -> Rational) -> IntMap Bool
           -> SweepM (Approx, IntMap Bool, [(Int, Int)])
boundSweep isMax j label fixed = do
  modify' (+ 1)
  let mgr = cManager j
      (val, values) = sweep certifiedArith isMax j mgr fixed label (cRoot j)
      centrals = IntMap.map (\(Approx v _) -> v) values
      corner = IntMap.union fixed
                 (sweepCorner isMax j mgr fixed (fromRational . label) centrals
                              (cRoot j))
  return (val, corner, wideVars j mgr fixed values)

-- | Still-free Knightian variables carried by more than one of the visited
--   nodes, with their widths.
wideVars :: Compiled a -> ADDManager -> IntMap Bool -> IntMap n -> [(Int, Int)]
wideVars j mgr fixed values =
  IntMap.toList (IntMap.filterWithKey (\v w -> w > 1 && notFixed v) counts)
  where
    notFixed v = not (IntMap.member v fixed)
    counts = L.foldl' step IntMap.empty (IntMap.keys values)
    step acc nid =
      let v = unVarLabel (addVar (nodeTable mgr IntMap.! nid))
      in case cWeights j IntMap.! v of
           Knight _ -> IntMap.insertWith (+) v 1 acc
           Prob _   -> acc

-- | The arithmetic a sweep runs in.  'exactArith' is the ground truth;
--   'certifiedArith' trades exactness for speed while staying honest about
--   it, carrying the rounding error alongside the value.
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

-- | A double-precision value with a certified absolute error radius: the
--   exact value provably lies within it.  The per-operation slack is an
--   order of magnitude above the IEEE rounding unit, which also covers the
--   rounding of the error arithmetic itself.
data Approx = Approx !Double !Double

slack :: Double -> Double
slack v = abs v * 1e-15 + 1e-300

aRational :: Rational -> Approx
aRational r = let v = fromRational r in Approx v (slack v)

-- | The probability is an exact 'Double' weight, so only the products and
--   the sum round; a slack per operand covers cancellation, whose error is
--   relative to the inputs rather than the result.
aAffine :: Double -> Approx -> Approx -> Approx
aAffine p (Approx hv he) (Approx lv le) =
  let v = p * hv + (1 - p) * lv
  in Approx v (p * he + (1 - p) * le + slack hv + slack lv + slack v)

-- | The larger error is kept whichever child is chosen: a comparison the
--   rounding could have flipped then still brackets the true optimum.
aChoose :: Bool -> Approx -> Approx -> Approx
aChoose isMax (Approx a e) (Approx b f) =
  Approx (if isMax then max a b else min a b) (max e f)

-- | Bottom-up value of every node reachable under an assignment, together
--   with those values.  Assigned Knightian variables follow the assignment
--   and only their chosen branch is descended, so the memo holds exactly the
--   reachable nodes; free ones take the local optimum, which
--   over-approximates unless the width certificate holds.
sweep :: SweepArith n -> Bool -> Compiled a -> ADDManager -> IntMap Bool
      -> (Terminal -> Rational) -> ADD -> (n, IntMap n)
sweep arith isMax j mgr assign label root = runState (go root) IntMap.empty
  where
    go (ADDTerm t) = return (fromLabel arith (label t))
    go (ADDRef (NodeId n)) = do
      cached <- gets (IntMap.lookup n)
      case cached of
        Just val -> return val
        Nothing  -> do
          let ADDNode v lo hi = nodeTable mgr IntMap.! n
          val <- case cWeights j IntMap.! unVarLabel v of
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

-- | One corner consistent with a sweep's local choices: descend both
--   children of probabilistic nodes but only the chosen child of Knightian
--   nodes.  A variable met again reuses the choice already recorded rather
--   than recomputing it, so the walk follows a single valuation; recomputing
--   would descend one branch while recording another and could leave a
--   reachable variable unassigned.  The result therefore covers every
--   Knightian variable reachable under itself.
sweepCorner :: Ord n => Bool -> Compiled a -> ADDManager -> IntMap Bool -> (Terminal -> n)
            -> IntMap n -> ADD -> IntMap Bool
sweepCorner isMax j mgr assign label values root =
  snd (go (IntSet.empty, IntMap.empty) root)
  where
    valueOf (ADDTerm t)         = label t
    valueOf (ADDRef (NodeId n)) = values IntMap.! n
    go acc (ADDTerm _) = acc
    go acc@(seen, corner) (ADDRef (NodeId n))
      -- Choices only accumulate and never change, so a second visit to a
      -- node can add nothing.
      | IntSet.member n seen = acc
      | otherwise =
          let acc' = (IntSet.insert n seen, corner)
              ADDNode v lo hi = nodeTable mgr IntMap.! n
          in case cWeights j IntMap.! unVarLabel v of
               Prob _ -> go (go acc' lo) hi
               Knight _ ->
                 let key = unVarLabel v
                     b | Just fixed <- IntMap.lookup key assign = fixed
                       | Just made  <- IntMap.lookup key corner = made
                       | isMax     = valueOf hi >= valueOf lo
                       | otherwise = valueOf hi <= valueOf lo
                 in go (IntSet.insert n seen, IntMap.insert key b corner)
                       (if b then hi else lo)

-- | The labelled expectation at one corner.  An unassigned Knightian node
--   is an error rather than a local optimum: silently optimising one here
--   would report a bound no valuation achieves.
valueAt :: Compiled a -> (Terminal -> Rational) -> IntMap Bool -> Rational
valueAt j label assign = evalState (go (cRoot j)) IntMap.empty
  where
    mgr = cManager j
    go (ADDTerm t) = return (label t)
    go (ADDRef (NodeId n)) = do
      cached <- gets (IntMap.lookup n)
      case cached of
        Just val -> return val
        Nothing  -> do
          let ADDNode v lo hi = nodeTable mgr IntMap.! n
          val <- case cWeights j IntMap.! unVarLabel v of
            Prob p -> do
              loV <- go lo
              hiV <- go hi
              let q = toRational p
              return (q * hiV + (1 - q) * loV)
            Knight _ -> case IntMap.lookup (unVarLabel v) assign of
              Just b  -> go (if b then hi else lo)
              Nothing -> error "Imp.Inference.Sweep: corner misses a reachable variable"
          modify' (IntMap.insert n val)
          return val
