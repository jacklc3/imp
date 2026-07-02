module Imp.Inference.Optimize
  ( credalOptimizeExpectation
  , credalOptimizeProbability
  ) where

import Data.Bool (bool)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Vector as V

import Imp.BDD
import Imp.DSL (Imp)
import Imp.BDD.Compile (compile, CompileState(..))
import Imp.BDD.WMC
import Imp.Semiring

-- | Gradient ascent over the Knightian variables to maximize E[f] over
--   the credal set.
--
--   Each Knightian variable has a weight p ∈ [0, 1] representing the
--   probability of it being True.  The program is compiled once, and
--   gradient ascent optimizes these weights using forward-mode AD
--   ('DualS') through the WMC.
--
--   Returns @(weights, expectation)@ where @weights@ is a list of
--   @(name, weight)@ pairs for each Knightian variable.
--
--   Example — find the distribution in the credal set of 'robot5' that
--   maximizes E[reward] where reaching the goal gives +10 and staying
--   at P1 gives −1:
--
--   @
--   let reward v = case v of B -> 10; G -> -1; R -> 0
--   let (weights, val) = credalOptimizeExpectation 200 0.1 robot5 reward
--   -- weights = [(\"move1.d1\", p1), (\"move1.d2\", p2), ...]
--   -- val     = E[reward] at those weights
--   @
--
--   Stops early when the squared gradient norm falls below @1e-12@,
--   so @nSteps@ is a maximum iteration count.
--
--   Use a negative learning rate for gradient /descent/ (minimization).
credalOptimizeExpectation :: Ord a
                         => Int              -- ^ number of gradient steps
                         -> Double           -- ^ learning rate
                         -> Imp g a          -- ^ program with Knightian variables
                         -> (a -> Double)    -- ^ scoring function
                         -> ([(String, Double)], Double)
credalOptimizeExpectation nSteps lr prog score =
  let (worlds, st) = compile prog
      mgr = csMgr st
      baseWeights = csWeights st
      knightVars = reverse (csKnightVars st)  -- in creation order
      nK = length knightVars
      knightLabels = map snd knightVars
      knightNames = map fst knightVars
      -- Pre-compute scored worlds: each world contributes f(v) * WMC(guard)
      scoredWorlds = [(score v, g) | (v, g) <- worlds, score v /= 0]

      -- Initial weights: 0.5 for each Knightian variable
      initParams = V.replicate nK 0.5

      go 0 params = params
      go n params =
        let (_, grad) = evalGrad params
            gradNorm = V.sum (V.map (\x -> x * x) grad)
            clamp x = max 0 (min 1 x)
            params' = V.zipWith (\p g -> clamp (p + lr * g)) params grad
        in if gradNorm < 1e-12
           then params
           else go (n - 1) params'

      -- Build DualS weights: Knightian vars get gradient slots,
      -- probabilistic vars keep their fixed weights (constant in the gradient).
      buildDualWeights :: V.Vector Double -> WMCParams DualS
      buildDualWeights params =
        let realW = wmcWeights baseWeights
            -- Start with probabilistic variable weights (constant, zero gradient)
            probDual = foldl' (\wp vl ->
              case IntMap.lookup (varLabelId vl) realW of
                   Just (RealS wLo, RealS wHi) ->
                     setWeight vl (dualConst wLo, dualConst wHi) wp
                   _ -> wp
              ) emptyParams (csProbVars st)
            -- Add Knightian variable weights with gradient slots
        in foldl' (\wp (i, vl) ->
              let p = params V.! i
                  wLo = DualS (1 - p) (V.generate nK (\j -> if j == i then -1 else 0))
                  wHi = dualVar nK i p
              in setWeight vl (wLo, wHi) wp
           ) probDual (zip [0..] knightLabels)

      -- Evaluate E[f] and its gradient w.r.t. Knightian weights.
      -- E[f] = sum_v f(v) * WMC(guard_v)
      evalGrad :: V.Vector Double -> (Double, V.Vector Double)
      evalGrad params =
        let dualWeights = buildDualWeights params
            -- For each scored world (f(v), guard), compute f(v) * WMC(guard)
            contributions = [ dualConst fv .*. wmc mgr dualWeights g
                            | (fv, g) <- scoredWorlds ]
            DualS totalE totalGrad = foldl' (.+.) zero contributions
        in (totalE, if V.null totalGrad then V.replicate nK 0 else totalGrad)

      finalParams = go nSteps initParams
      (finalVal, _) = evalGrad finalParams
  in (zip knightNames (V.toList finalParams), finalVal)

-- | Gradient ascent over the Knightian variables to maximize P(event).
--   Convenience wrapper around 'credalOptimizeExpectation' with an indicator
--   scoring function.
credalOptimizeProbability :: Ord a
                         => Int              -- ^ number of gradient steps
                         -> Double           -- ^ learning rate
                         -> Imp g a          -- ^ program with Knightian variables
                         -> (a -> Bool)      -- ^ event predicate
                         -> ([(String, Double)], Double)
credalOptimizeProbability nSteps lr prog predicate =
  credalOptimizeExpectation nSteps lr prog (bool 0 1 . predicate)
