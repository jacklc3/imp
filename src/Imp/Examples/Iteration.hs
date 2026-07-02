{-# LANGUAGE QualifiedDo, RebindableSyntax #-}

module Imp.Examples.Iteration where

import Imp.Prelude as Imp

import Imp.Examples.Knightian (Three(..))

-- | Iteration demo: random walks with imprecise step probability.
--
--   At each step, move right with P ∈ [0.3, 0.7].
--   Final position mapped to Three: 0 → R, 1 → G, ≥2 → B.
--
--   Key observations (symmetric intervals):
--     • Each iteration adds a Knightian choice (the grade grows)
--     • Symmetric valuations collapse: (hi,lo) ≡ (lo,hi)
--       because only the /count/ of hi-choices matters
--     • n steps: 2^n valuations → (n+1) distinct vertices
--     • All distinct vertices are extreme (no interior points)
--       because the binomial structure traces a convex curve
--
--   The symmetric walks use 'intervalMap', the graded equivalent
--   of @mapM@: each type-level name gets an independent interval choice.

-- | Map step outcomes to Three based on count of right-steps.
countToThree :: [Bool] -> Three
countToThree steps = case length (filter id steps) of
  0 -> R; 1 -> G; _ -> B

walk1 :: Imp '["s1"] Three
walk1 = Imp.do
  steps <- intervalMap @'["s1"] 0.3 0.7
  Imp.return (countToThree steps)

walk2 :: Imp '["s1", "s2"] Three
walk2 = Imp.do
  steps <- intervalMap @'["s1", "s2"] 0.3 0.7
  Imp.return (countToThree steps)

walk3 :: Imp '["s1", "s2", "s3"] Three
walk3 = Imp.do
  steps <- intervalMap @'["s1", "s2", "s3"] 0.3 0.7
  Imp.return (countToThree steps)

-- | Asymmetric intervals break the swap-symmetry.
--
--   With different interval widths, (hi₁,lo₂,lo₃) ≠ (lo₁,hi₂,lo₃)
--   because the actual flip probabilities differ.
--   All 8 valuations can give distinct distributions.
--
--   On the 2-simplex (3 outcomes), 8 points means some
--   may be interior to the convex hull — they are valid
--   credal set vertices but not extreme points.
--
--   Note: asymmetric intervals need explicit per-step specification;
--   'intervalMap' applies the same bounds to every name.
walk3Asym :: Imp '["s1", "s2", "s3"] Three
walk3Asym = Imp.do
  s1 <- interval @"s1" 0.1 0.9
  s2 <- interval @"s2" 0.3 0.7
  s3 <- interval @"s3" 0.45 0.55
  let pos = (if s1 then 1 else 0) + (if s2 then 1 else 0)
            + (if s3 then 1 else 0) :: Int
  Imp.return $ case pos of { 0 -> R; 1 -> G; _ -> B }
