{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE UndecidableInstances #-}

-- | A benchmark family with tunable Knightian width, to show the crossover
--   between the one-pass sweep and its branch-and-bound fallback.
--
--   @N@ is the number of interval-valued names, all of them read in two
--   contexts: an outer flip picks between two copies of the same
--   stick-breaking chain, whose outcomes are tagged differently.  Every name
--   lands on two nodes of the joint diagram, so the width certificate fails
--   for all @N@ and the sweep must branch.  Compare @bench-ellsberg@, which
--   is the same chain read once and so all width 1.
--
--   The chain shape matters for a reason unrelated to width:
--   'Imp.Diagram.Compile.compile' re-enters the continuation once per outcome of
--   each bind, so a chain in which both branches continue costs
--   exponentially in @N@ to compile.  Here one branch always stops, which
--   keeps compilation linear and leaves inference as the cost measured.

module Main where

import qualified Imp
import Imp.DSL (Imp, interval, IfThenElse(..))
import Imp.DSL.Combinators (GenNames)
import Imp.DSL.Grade (Merge, Union)

import Prelude
import GHC.TypeLits (KnownSymbol, Nat, Symbol)

import Bench
  ( BenchCase(..)
  , BenchConfig(..)
  , defaultConfig
  , runAll
  )

type family ChainGrade (names :: [Symbol]) :: [Symbol] where
  ChainGrade '[]       = '[]
  ChainGrade (n ': ns) = Merge '[n] (ChainGrade ns)

-- | Stick-breaking chain over interval-valued stop probabilities, returning
--   the index it stopped at.
class Chain (names :: [Symbol]) where
  chain :: Int -> Imp (ChainGrade names) Int

instance Chain '[] where
  chain = Imp.return

instance (KnownSymbol n, Chain ns) => Chain (n ': ns) where
  chain i = Imp.do
    stop <- interval @n 0.3 0.7
    if stop then Imp.return i else chain @ns (i + 1)

-- | The same chain in both branches of a flip, tagged by which branch ran.
--   Sharing the names across the branches is what widens them; the tag is
--   what keeps the two copies from reducing to one.
-- The two branches carry the same grade, but GHC needs the idempotence of
-- 'Union' spelled out at each use site.
mkWidth :: forall (n :: Nat).
           ( Chain (GenNames n "w")
           , Union (ChainGrade (GenNames n "w")) (ChainGrade (GenNames n "w"))
               ~ ChainGrade (GenNames n "w")
           ) => Imp (ChainGrade (GenNames n "w")) (Bool, Int)
mkWidth = Imp.do
  branch <- Imp.flip 0.5
  if branch
    then Imp.fmap (\i -> (True,  i)) (chain @(GenNames n "w") 0)
    else Imp.fmap (\i -> (False, i)) (chain @(GenNames n "w") 0)

-- | An event depending on every stop probability in the chain.
evenStop :: (Bool, Int) -> Bool
evenStop (_, i) = even i

benchCases :: [BenchCase]
benchCases =
  [ BenchCase 1  (mkWidth @1)  evenStop
  , BenchCase 2  (mkWidth @2)  evenStop
  , BenchCase 3  (mkWidth @3)  evenStop
  , BenchCase 4  (mkWidth @4)  evenStop
  , BenchCase 5  (mkWidth @5)  evenStop
  , BenchCase 6  (mkWidth @6)  evenStop
  , BenchCase 7  (mkWidth @7)  evenStop
  , BenchCase 8  (mkWidth @8)  evenStop
  , BenchCase 9  (mkWidth @9)  evenStop
  , BenchCase 10 (mkWidth @10) evenStop
  , BenchCase 11 (mkWidth @11) evenStop
  , BenchCase 12 (mkWidth @12) evenStop
  , BenchCase 13 (mkWidth @13) evenStop
  , BenchCase 14 (mkWidth @14) evenStop
  ]

-- | Branch and bound is exponential in the number of wide names, so the
--   sweep is capped a little above enumeration rather than run to the sizes
--   the width-1 families reach.
widthConfig :: BenchConfig
widthConfig = defaultConfig
  { bcReps         = 3
  , bcGradSteps    = 20
  , bcGradLR       = 0.2
  , bcMaxExactN    = Just 12
  , bcMaxSymbolicN = Just 12
  , bcMaxSweepN    = Just 14
  }

main :: IO ()
main = runAll widthConfig benchCases
