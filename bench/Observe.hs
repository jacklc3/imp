{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE UndecidableInstances #-}

-- | An n-name stick-break-chain benchmark with an observe at every step.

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
