{-# LANGUAGE QualifiedDo, RebindableSyntax #-}

module Imp.Examples.Knightian where

import Imp.Prelude as Imp

data Three = R | G | B
  deriving (Eq, Ord, Show)

-- | Dependent Knightian choices (Figure 1(b), Liell-Cock & Staton, POPL 2025).
--   One Knightian choice, one Bernoulli.  Both branches share the same
--   Knightian variable, so the adversary's choice is correlated.
--
--   @
--   x <- knight(a1) ; z <- bernoulli ;
--   if z then (if x then return r else return g)
--        else (if x then return r else return b)
--   @
--
--   Credal set: LINE SEGMENT from (1,0,0) to (0, 1/2, 1/2)
--
--   Vertices:
--     a1=True  → delta_r          = (1,   0,   0  )
--     a1=False → 1/2 g + 1/2 b   = (0,   1/2, 1/2)
dependent :: Imp '["a1"] Three
dependent = Imp.do
  x <- knight @"a1"
  z <- flip 0.5
  Imp.return $ if z then (if x then R else G)
                     else (if x then R else B)

-- | Independent Knightian choices (Figure 1(c), Liell-Cock & Staton, POPL 2025).
--   Two independent Knightian choices, one Bernoulli.
--
--   @
--   x <- knight(a1) ; y <- knight(a2) ; z <- bernoulli ;
--   if z then (if x then return r else return g)
--        else (if y then return r else return b)
--   @
--
--   Credal set: QUADRILATERAL (parallelogram) with 4 vertices.
--
--   Vertices:
--     (a1=T, a2=T) → delta_r                  = (1,   0,   0  )
--     (a1=T, a2=F) → 1/2 r + 1/2 b            = (1/2, 0,   1/2)
--     (a1=F, a2=T) → 1/2 g + 1/2 r            = (1/2, 1/2, 0  )
--     (a1=F, a2=F) → 1/2 g + 1/2 b            = (0,   1/2, 1/2)
--
--   This is strictly larger than 'dependent' because the two Knightian
--   choices are independent (different names).
independent :: Imp '["a1", "a2"] Three
independent = Imp.do
  x <- knight @"a1"
  y <- knight @"a2"
  z <- flip 0.5
  Imp.return $ if z then (if x then R else G)
                     else (if y then R else B)

-- | Independent Knightian choices using graded @if@.
--   Semantically equivalent to 'independent', but written with
--   monadic branching: each branch of the @if@ samples a different
--   Knightian variable.  The grades @'[\"a1\"]@ and @'[\"a2\"]@ are
--   automatically joined to @'[\"a1\", \"a2\"]@ via 'Union' and
--   'ImpBranch'.
independent2 :: Imp '["a1", "a2"] Three
independent2 = Imp.do
  x <- flip 0.5
  if x then Imp.do
    y <- knight @"a1"
    Imp.return (if y then R else G)
  else Imp.do
    y <- knight @"a2"
    Imp.return (if y then R else B)

-- | Knightian coin: adversary chooses True or False.
--   P(True) in [0, 1].
knightianCoin :: Imp '["c"] Bool
knightianCoin = knight @"c"

-- | Pure Knightian uncertainty (no probabilistic choices).
pureKnightian :: Imp '["x", "y"] Bool
pureKnightian = Imp.do
  x <- knight @"x"
  y <- knight @"y"
  Imp.return (x && y)
