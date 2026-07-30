-- | Exact credal inference via a symbolic (multilinear-polynomial) semiring.
--
--   A single WMC pass over 'PolyS' produces, for each return value @v@, the
--   unnormalized probability @f_v(p)@ as a multilinear polynomial in the
--   Knightian parameters @p@, together with the total-mass polynomial
--   @Z(p) = Σ_v f_v(p)@.  Because the polynomial keeps the exact algebraic
--   dependence on each @p_i@ (in particular @(1 - p_i) + p_i = 1@ and the
--   reuse of the same parameter across guards), this avoids the dependency
--   problem that makes the 'IntervalS' approximation loose — the bounds are
--   exact, matching enumeration.
--
--   Exact bounds are then extracted by optimizing the linear-fractional
--   objective @N(p)/Z(p)@ over the parameter box @[0,1]^K@.  Since the
--   objective is monotone in each coordinate (numerator and denominator are
--   both affine in @p_i@ with the others fixed), its extrema lie at box
--   /corners/, so a depth-@K@ branch-and-bound that fixes each parameter to
--   @{0,1}@ — pruning subtrees with a sound interval relaxation — finds them
--   exactly.  This is the same answer as 'Imp.Inference.marginal' /
--   'Imp.Inference.intervalProbability', but the BDD is traversed once
--   (symbolically) instead of once per Knightian valuation.
module Imp.Inference.Symbolic
  ( marginalSymbolic
  , intervalProbabilitySymbolic
  , intervalExpectationSymbolic
  ) where

import Data.Bits (bit, testBit, clearBit)
import qualified Data.Map.Strict as Map

import Imp.BDD.Compile (compile)
import Imp.BDD.WMC (Weight(..), wmcBatch)
import Imp.DSL (Imp)
import Imp.Semiring

-- ---------------------------------------------------------------------------
-- Symbolic WMC: one pass to per-value polynomials
-- ---------------------------------------------------------------------------

-- | The polynomial reading of the variable weights.
polyWeights :: Weight -> (PolyS, PolyS)
polyWeights w =
  let polyConst p = PolyS (if p == 0 then Map.empty else Map.singleton 0 p)
  in case w of
    Prob p   -> (polyConst (1 - p), polyConst p)
    Knight i -> ( PolyS (Map.fromList [(0, 1), (bit i, -1)])
                , PolyS (Map.singleton (bit i) 1) )

compilePolys :: Ord a => Imp g a -> ([(a, PolyS)], PolyS, Int)
compilePolys prog =
  let (mgr, weights, knights, worlds) = compile prog
      perVal = wmcBatch polyWeights mgr weights worlds
      total  = sumS (map snd perVal)
  in (perVal, total, Map.size knights)

-- ---------------------------------------------------------------------------
-- Public entry points
-- ---------------------------------------------------------------------------

-- | Exact per-value marginal bounds, computed symbolically.
marginalSymbolic :: Ord a => Imp g a -> [(a, Double, Double)]
marginalSymbolic prog =
  let (perVal, total, k) = compilePolys prog
  in [ let (lo, hi) = optimizeRatio k f total in (v, lo, hi)
     | (v, f) <- perVal ]

-- | Exact lower and upper probability of an event, computed symbolically.
intervalProbabilitySymbolic :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilitySymbolic prog predicate =
  let (perVal, total, k) = compilePolys prog
      num = sumS [f | (v, f) <- perVal, predicate v]
  in optimizeRatio k num total

-- | Exact lower and upper expectation of a real-valued function, computed symbolically.
intervalExpectationSymbolic :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationSymbolic prog score =
  let (perVal, total, k) = compilePolys prog
      num = sumS [scalePoly (score v) f | (v, f) <- perVal]
  in optimizeRatio k num total

-- ---------------------------------------------------------------------------
-- Branch-and-bound over the parameter box [0,1]^K
-- ---------------------------------------------------------------------------

-- | Exact @(min, max)@ of @N(p)/Z(p)@ over the feasible corners of
--   @[0,1]^K@, by branch-and-bound.  A corner is feasible iff @Z > 0@;
--   infeasible (zero-mass) corners are discarded, exactly as the
--   enumeration methods discard zero-mass valuations.  Errors if the credal
--   set is empty (no feasible corner).
optimizeRatio :: Int -> PolyS -> PolyS -> (Double, Double)
optimizeRatio k num den =
  let free = [0 .. k - 1]
      hiV  = bnbMax free num den (-1 / 0)
      loV  = negate (bnbMax free (negatePoly num) den (-1 / 0))
  in if isInfinite hiV
       then error "No feasible probabilities"
       else (loV, hiV)

-- | Maximize @N/Z@ over the corners reachable by fixing the remaining free
--   parameters to @{0,1}@, given the best value @inc@ found so far.
bnbMax :: [Int] -> PolyS -> PolyS -> Double -> Double
bnbMax [] num den inc =
  -- Leaf: every parameter fixed, so both polynomials are constants.
  let nv = constTerm num
      zv = constTerm den
  in if zv > 0 then max inc (nv / zv) else inc
bnbMax (i : rest) num den inc
  -- Prune: a sound over-estimate of this subtree's best cannot beat inc.
  | ratioUpperBound num den <= inc = inc
  | otherwise =
      let inc0 = bnbMax rest (substPoly i 0 num) (substPoly i 0 den) inc
      in bnbMax rest (substPoly i 1 num) (substPoly i 1 den) inc0

-- | Sound upper bound on @N/Z@ over the current sub-box (free parameters in
--   @[0,1]@), used only for pruning, so looseness costs speed, not
--   correctness.
ratioUpperBound :: PolyS -> PolyS -> Double
ratioUpperBound num den =
  let (_,   nHi) = polyBox num
      (zLo, zHi) = polyBox den
  in if zLo > 0
       then nHi / (if nHi >= 0 then zLo else zHi)
       else 1 / 0

-- | Interval enclosure of a multilinear polynomial over @[0,1]^free@: the
--   constant term, plus each other monomial contributing @[min(c,0),max(c,0)]@
--   since each product of parameters lies in @[0,1]@.
polyBox :: PolyS -> (Double, Double)
polyBox (PolyS m) =
  let c0   = Map.findWithDefault 0 0 m
      rest = [c | (mask, c) <- Map.toList m, mask /= 0]
  in ( c0 + sum (filter (< 0) rest)
     , c0 + sum (filter (> 0) rest) )

-- | The constant term (value once every parameter is fixed).
constTerm :: PolyS -> Double
constTerm (PolyS m) = Map.findWithDefault 0 0 m

-- | Substitute parameter @i := v@ into the polynomial.  Monomials containing
--   @p_i@ have their coefficient scaled by @v@ and the bit cleared, possibly
--   merging into a lower monomial.
substPoly :: Int -> Double -> PolyS -> PolyS
substPoly i v (PolyS m) = PolyS $ Map.filter (/= 0) $ Map.fromListWith (+)
  [ if testBit mask i then (clearBit mask i, c * v) else (mask, c)
  | (mask, c) <- Map.toList m
  ]

negatePoly :: PolyS -> PolyS
negatePoly (PolyS m) = PolyS (Map.map negate m)

scalePoly :: Double -> PolyS -> PolyS
scalePoly s (PolyS m)
  | s == 0    = PolyS Map.empty
  | otherwise = PolyS (Map.map (* s) m)
