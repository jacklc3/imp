{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE UndecidableInstances #-}

-- | An n-name benchmark where every Knightian variable has width 2.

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

class Chain (names :: [Symbol]) where
  chain :: Int -> Imp (ChainGrade names) Int

instance Chain '[] where
  chain = Imp.return

instance (KnownSymbol n, Chain ns) => Chain (n ': ns) where
  chain i = Imp.do
    stop <- interval @n 0.3 0.7
    if stop then Imp.return i else chain @ns (i + 1)

-- | The same chain in both branches of a flip, tagged by the branch.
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
