{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Robot IMDP benchmark: an n-step robot on @{0, 1, 2}@ where each
--   step moves right with probability in @[0.6, 0.9]@.
module Main where

import GHC.TypeLits (Nat)

import Imp.DSL (Imp, interval, foldN, TagFold)
import Imp.DSL.Grade (ConcatMapTag, GenNames)
import Imp.Examples.IMDP (Pos(..), step)

import Bench
  ( BenchCase(..)
  , BenchConfig(..)
  , defaultConfig
  , runAll
  )

robotStep :: Imp '["d"] Bool
robotStep = interval @"d" 0.6 0.9

mkRobot :: forall (n :: Nat). TagFold (GenNames n "t") '["d"]
        => Imp (ConcatMapTag (GenNames n "t") '["d"]) Pos
mkRobot = foldN @n @"t" robotStep P0 (\pos mv -> step pos mv)

benchCases :: [BenchCase]
benchCases =
  [ BenchCase 1 (mkRobot @1) (== P2)
  , BenchCase 2 (mkRobot @2) (== P2)
  , BenchCase 3 (mkRobot @3) (== P2)
  , BenchCase 4 (mkRobot @4) (== P2)
  , BenchCase 5 (mkRobot @5) (== P2)
  , BenchCase 6 (mkRobot @6) (== P2)
  , BenchCase 7 (mkRobot @7) (== P2)
  , BenchCase 8 (mkRobot @8) (== P2)
  ]

robotConfig :: BenchConfig
robotConfig = defaultConfig
  { bcGradSteps  = 10
  , bcGradLR     = 0.1
  , bcGradBounds = False
  }

main :: IO ()
main = runAll robotConfig benchCases
