module Imp.Inference.Optimize
  ( credalOptimizeExpectation
  , credalOptimizeProbability
  ) where

import Data.Bool (bool)
import Data.List (sortOn)
import Data.Ord (clamp)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V

import Imp.BDD.Compile (compile)
import Imp.BDD.WMC (Weight(..), wmcBatch)
import Imp.DSL (Imp)
import Imp.Semiring

-- | Create a constant dual number.
dualConst :: Double -> DualS
dualConst x = DualS x V.empty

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
--   Returns @(weights, expectation)@ where @weights@ is a list of
--   @(name, weight)@ pairs for each Knightian variable, in allocation order.
--
--   Stops early when the gradient magnitude falls below @1e-6@.
--
--   Use a negative learning rate for gradient /descent/ (minimization).
credalOptimizeExpectation :: Ord a
                          => Imp g a          -- ^ program
                          -> (a -> Double)    -- ^ scoring function
                          -> Int              -- ^ maximum steps
                          -> Double           -- ^ learning rate
                          -> ([(String, Double)], Double)
credalOptimizeExpectation prog score steps lr =
  let (mgr, weights, knights, worlds) = compile prog
      names = map fst (sortOn snd (Map.toList knights))
      scale s (DualS e de) = DualS (s * e) (V.map (s *) de)
      go n params =
        let DualS e de = sumS [ scale (score v) m
                              | (v, m) <- wmcBatch (dualWeights params) mgr weights worlds ]
        in if n <= 0 || V.sum (V.map (\x -> x * x) de) < 1e-12
             then (zip names (V.toList params), e)
             else go (n - 1) (V.zipWith (\p dp -> clamp (0, 1) (p + lr * dp)) params de)
  in go steps (V.replicate (Map.size knights) 0.5)

-- | Gradient ascent over the Knightian variables to maximize P(event).
credalOptimizeProbability :: Ord a
                          => Imp g a          -- ^ program
                          -> (a -> Bool)      -- ^ event predicate
                          -> Int              -- ^ maximum steps
                          -> Double           -- ^ learning rate
                          -> ([(String, Double)], Double)
credalOptimizeProbability prog predicate steps lr =
  credalOptimizeExpectation prog (bool 0 1 . predicate) steps lr
