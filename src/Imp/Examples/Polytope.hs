{-# LANGUAGE QualifiedDo, RebindableSyntax #-}

module Imp.Examples.Polytope where

import Imp.Prelude as Imp

import Imp.Examples.Knightian (Three(..))

-- | Two independent intervals composed to give a distribution over {R, G, B}.
--
--   @
--   p <- interval \@\"p\" 0.2 0.8
--   q <- interval \@\"q\" 0.3 0.7
--   if p then R else (if q then G else B)
--   @
--
--   The credal set is a quadrilateral in the simplex with 4 vertices
--   (one for each combination of the adversary's choices for p and q):
--
--     (p=hi, q=hi) → R=0.8, G=0.14, B=0.06
--     (p=hi, q=lo) → R=0.8, G=0.06, B=0.14
--     (p=lo, q=hi) → R=0.2, G=0.56, B=0.24
--     (p=lo, q=lo) → R=0.2, G=0.24, B=0.56
polytope :: Imp '["p", "q"] Three
polytope = Imp.do
  p <- interval @"p" 0.2 0.8
  q <- interval @"q" 0.3 0.7
  Imp.return $ if p then R else (if q then G else B)

-- | A single interval over Booleans: P(True) ∈ [0.3, 0.7].
--   Credal set is a line segment from (0.3, 0.7) to (0.7, 0.3)
--   in the (True, False) space.
boolInterval :: Imp '["b"] Bool
boolInterval = interval @"b" 0.3 0.7

-- | Three intervals composed to give a finer polytope.
--   Uses an if-else cascade to map three interval outcomes to {R, G, B}.
--
--   The credal set has 2^3 = 8 vertices in the simplex.
finePolytope :: Imp '["b", "g", "r"] Three
finePolytope = Imp.do
  r <- interval @"r" 0.2 0.5
  g <- interval @"g" 0.2 0.5
  b <- interval @"b" 0.2 0.5
  Imp.return $ if r then R else (if g then G else (if b then B else R))
