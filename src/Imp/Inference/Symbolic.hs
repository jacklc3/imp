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

import Data.Bits (testBit, clearBit)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map

import Imp.BDD
import Imp.BDD.Compile (CompileState(..), compile)
import Imp.BDD.WMC
import Imp.DSL (Imp)
import Imp.Semiring

-- ---------------------------------------------------------------------------
-- Symbolic WMC: one pass to per-value polynomials
-- ---------------------------------------------------------------------------

-- | Build 'WMCParams' with 'PolyS' weights.  Probabilistic variables get
--   constant polynomials (their fixed Bernoulli weights); Knightian variable
--   @i@ gets @(1 - p_i, p_i)@, introducing parameter @i@.  Mirrors
--   'Imp.Inference.Optimize'\'s @buildDualWeights@ — the dual-number
--   gradient is the degree-≤1 truncation of this polynomial.
buildPolyWeights :: CompileState -> [VarLabel] -> WMCParams PolyS
buildPolyWeights st knightLabels =
  let realW = wmcWeights (csWeights st)
      probPart = foldl' (\wp vl ->
        case IntMap.lookup (varLabelId vl) realW of
          Just (RealS wLo, RealS wHi) ->
            setWeight vl (polyConst wLo, polyConst wHi) wp
          _ -> wp
        ) emptyParams (csProbVars st)
  in foldl' (\wp (i, vl) ->
        setWeight vl (polyComplement i, polyVar i) wp
     ) probPart (zip [0 ..] knightLabels)

-- | Compile a program to per-value polynomials @f_v(p)@, the total-mass
--   polynomial @Z(p) = Σ_v f_v@, and the number of Knightian parameters.
compilePolys :: Ord a => Imp g a -> ([(a, PolyS)], PolyS, Int)
compilePolys prog =
  let (worlds, st) = compile prog
      mgr          = csMgr st
      -- Knightian variables in creation order (csKnightVars is reversed).
      knightLabels = map snd (reverse (csKnightVars st))
      nK           = length knightLabels
      polyW        = buildPolyWeights st knightLabels
      -- Group guards by return value, WMC them all under a shared memo,
      -- then sum the per-guard polynomials back per value.
      byVal        = Map.toList (Map.fromListWith (++) [(v, [g]) | (v, g) <- worlds])
      allGuards    = concatMap snd byVal
      polys        = wmcBatch mgr polyW allGuards
      grouped      = chunksOf (map (length . snd) byVal) polys
      perVal       = zipWith (\(v, _) ps -> (v, sumPolys ps)) byVal grouped
      total        = sumPolys (map snd perVal)
  in (perVal, total, nK)

-- | Split a flat list back into chunks of the given sizes.
chunksOf :: [Int] -> [a] -> [[a]]
chunksOf []     _  = []
chunksOf (n:ns) xs = let (h, t) = splitAt n xs in h : chunksOf ns t

sumPolys :: [PolyS] -> PolyS
sumPolys = foldl' (.+.) zero

-- ---------------------------------------------------------------------------
-- Public entry points (mirror Imp.Inference's enumeration-based methods)
-- ---------------------------------------------------------------------------

-- | Exact per-value marginal bounds, computed symbolically.  Agrees with the
--   enumeration-based 'Imp.Inference.marginal' but traverses the BDD once.
marginalSymbolic :: Ord a => Imp g a -> [(a, Double, Double)]
marginalSymbolic prog =
  let (perVal, total, nK) = compilePolys prog
  in [ let (lo, hi) = optimizeRatio nK f total in (v, lo, hi)
     | (v, f) <- perVal ]

-- | Exact lower and upper probability of an event, computed symbolically.
intervalProbabilitySymbolic :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbabilitySymbolic prog predicate =
  let (perVal, total, nK) = compilePolys prog
      num = sumPolys [f | (v, f) <- perVal, predicate v]
  in optimizeRatio nK num total

-- | Exact lower and upper expectation of a real-valued function, computed
--   symbolically.  Tighter than 'Imp.Inference.intervalExpectationApprox':
--   the adversary's choice is optimized jointly across all return values,
--   not per value.
intervalExpectationSymbolic :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectationSymbolic prog score =
  let (perVal, total, nK) = compilePolys prog
      num = sumPolys [scalePoly (score v) f | (v, f) <- perVal]
  in optimizeRatio nK num total

-- ---------------------------------------------------------------------------
-- Branch-and-bound over the parameter box [0,1]^K
-- ---------------------------------------------------------------------------

-- | Exact @(min, max)@ of @N(p)/Z(p)@ over the feasible corners of
--   @[0,1]^K@, by branch-and-bound.  A corner is feasible iff @Z > 0@;
--   infeasible (zero-mass) corners are discarded, exactly as the
--   enumeration methods discard zero-mass valuations.  Errors if the credal
--   set is empty (no feasible corner).
optimizeRatio :: Int -> PolyS -> PolyS -> (Double, Double)
optimizeRatio nK num den =
  let free = [0 .. nK - 1]
      hiV  = bnbMax free num den (-1 / 0)
      -- min N/Z = -(max (-N)/Z)
      loV  = negate (bnbMax free (negatePoly num) den (-1 / 0))
  in if isInfinite hiV
       then error "optimizeRatio: no feasible valuation (credal set is empty)"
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
--   correctness.  Returns @+∞@ when @Z@ may vanish (no safe division).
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
