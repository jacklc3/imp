{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE UndecidableInstances #-}

-- | A conditioning-heavy benchmark family, to exercise the Dinkelbach loop
--   in the sweep backend.
--
--   @N@ is the number of interval-valued names.  Carrying the chain on
--   requires surviving an observe, which is only reached when the chain did
--   not stop, so the evidence probability varies across the credal set and
--   the target is a genuine ratio rather than a plain expectation.
--
--   As in @bench-width@, exactly one branch of each step continues, which
--   keeps compilation linear in @N@ rather than exponential.

module Main where

import qualified Imp
import Imp.DSL (Imp, interval, observe, IfThenElse(..))
import Imp.DSL.Combinators (GenNames)
import Imp.DSL.Grade (Merge)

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

-- | Stick-breaking chain where every step that carries on must also pass an
--   observe, so the surviving mass depends on the Knightian valuation.
class Filtered (names :: [Symbol]) where
  filtered :: Int -> Imp (ChainGrade names) Int

instance Filtered '[] where
  filtered = Imp.return

instance (KnownSymbol n, Filtered ns) => Filtered (n ': ns) where
  filtered i = Imp.do
    stop <- interval @n 0.3 0.7
    if stop
      then Imp.return i
      else Imp.do
        survives <- Imp.flip 0.9
        observe survives
        filtered @ns (i + 1)

mkObserve :: forall (n :: Nat).
             Filtered (GenNames n "o") => Imp (ChainGrade (GenNames n "o")) Int
mkObserve = filtered @(GenNames n "o") 0

-- | An event depending on every stop probability in the chain.
evenStop :: Int -> Bool
evenStop = even

benchCases :: [BenchCase]
benchCases =
  [ BenchCase 1  (mkObserve @1)  evenStop
  , BenchCase 2  (mkObserve @2)  evenStop
  , BenchCase 3  (mkObserve @3)  evenStop
  , BenchCase 4  (mkObserve @4)  evenStop
  , BenchCase 5  (mkObserve @5)  evenStop
  , BenchCase 6  (mkObserve @6)  evenStop
  , BenchCase 7  (mkObserve @7)  evenStop
  , BenchCase 8  (mkObserve @8)  evenStop
  , BenchCase 9  (mkObserve @9)  evenStop
  , BenchCase 10 (mkObserve @10) evenStop
  , BenchCase 12 (mkObserve @12) evenStop
  , BenchCase 14 (mkObserve @14) evenStop
  ]

observeConfig :: BenchConfig
observeConfig = defaultConfig
  { bcReps         = 3
  , bcGradSteps    = 20
  , bcGradLR       = 0.2
  , bcMaxExactN    = Just 12
  , bcMaxSymbolicN = Just 12
  , bcMaxSweepN    = Just 12
  }

main :: IO ()
main = runAll observeConfig benchCases
