{-# LANGUAGE QualifiedDo, RebindableSyntax #-}

module Imp.Examples.IMDP where

import Imp.Prelude as Imp

import Imp.Examples.Knightian (Three(..))

-- | Simple interval MDP: robot navigation on a line.
--
--   Robot starts at position 0 on {0, 1, 2}.
--   At each time step it tries to move right.
--   Success probability is imprecise: P(move) ∈ [0.6, 0.9].
--   Position 2 is absorbing (goal).
--
--   Mapped to Three: P0 → R, P1 → G, P2 → B.
--
--   Note: with identical intervals for each step, the symmetric
--   valuations (hi₁,lo₂) and (lo₁,hi₂) produce the same
--   distribution, just as in the random walk.

data Pos = P0 | P1 | P2 deriving (Eq, Ord, Show)

step :: Pos -> Bool -> Pos
step P2 _     = P2
step P1 True  = P2
step P1 False = P1
step P0 True  = P1
step P0 False = P0

toThree :: Pos -> Three
toThree P0 = R
toThree P1 = G
toThree P2 = B

-- | 2-step IMDP from position 0.
--
--   4 valuations → 3 distinct vertices (by symmetry):
--     (hi, hi): R=0.01,  G=0.18,  B=0.81
--     (hi, lo) = (lo, hi): R=0.04,  G=0.42,  B=0.54
--     (lo, lo): R=0.16,  G=0.48,  B=0.36
robot2 :: Imp '["t1", "t2"] Three
robot2 = Imp.do
  move1 <- interval @"t1" 0.6 0.9
  let pos1 = step P0 move1
  move2 <- interval @"t2" 0.6 0.9
  Imp.return (toThree (step pos1 move2))

-- | 3-step IMDP from position 0.
--   More uncertainty, larger credal set.
--
--   8 valuations → 4 distinct vertices:
--     0 hi-steps: low mobility, robot mostly stuck near start
--     3 hi-steps: high mobility, robot likely reaches goal
robot3 :: Imp '["t1", "t2", "t3"] Three
robot3 = Imp.do
  move1 <- interval @"t1" 0.6 0.9
  let pos1 = step P0 move1
  move2 <- interval @"t2" 0.6 0.9
  let pos2 = step pos1 move2
  move3 <- interval @"t3" 0.6 0.9
  Imp.return (toThree (step pos2 move3))

-- ---------------------------------------------------------------------------
-- Compositional robot: reusable dynamics with 'tag'
-- ---------------------------------------------------------------------------

-- | Three-way movement outcome.
data Move = Backwards | Stationary | Forwards
  deriving (Eq, Ord, Show)

-- | Step function with three-way movement: the robot can now blunder
--   and move backwards.  Position is clamped to {0, 1, 2} (absorbing
--   boundaries).
step3 :: Pos -> Move -> Pos
step3 P0 Backwards  = P0
step3 P0 Stationary = P0
step3 P0 Forwards   = P1
step3 P1 Backwards  = P0
step3 P1 Stationary = P1
step3 P1 Forwards   = P2
step3 P2 _          = P2   -- goal is absorbing

-- | Imprecise robot dynamics as a reusable subprogram.
--   Two Knightian choices determine the three-way movement:
--
--     * @d1@ governs P(Forwards)  ∈ [0.5, 0.8]
--     * @d2@ governs P(Backwards) ∈ [0.0, 0.2] (given not Forwards)
--
--   The remaining probability goes to Stationary.
--
--   This gives a 2-dimensional credal set over the transition kernel
--   at each time step.
robotDynamics :: Imp '["d1", "d2"] Move
robotDynamics = Imp.do
  goForward <- interval @"d1" 0.5 0.8
  goBack    <- interval @"d2" 0.0 0.2
  Imp.return $ if goForward then Forwards
               else if goBack then Backwards
               else Stationary

-- | Compositional 2-step robot using 'tag' to reuse 'robotDynamics'.
--   Each call to @tag \@\"moveN\" robotDynamics@ tags the Knightian
--   names @d1@, @d2@ with the tag, giving 4 independent Knightian choices:
--   @move1.d1@, @move1.d2@, @move2.d1@, @move2.d2@.
--
--   2^4 = 16 valuations.
robot5 :: Imp '["move1.d1", "move1.d2", "move2.d1", "move2.d2"] Three
robot5 = Imp.do
  move1 <- tag @"move1" robotDynamics
  let pos1 = step3 P1 move1
  move2 <- tag @"move2" robotDynamics
  Imp.return (toThree (step3 pos1 move2))
