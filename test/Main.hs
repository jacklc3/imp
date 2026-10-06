module Main where

import Test.Tasty
import qualified Test.Semiring as Semiring
import qualified Test.Diagram as Diagram
import qualified Test.DSL as DSL
import qualified Test.Combinators as Combinators
import qualified Test.Inference as Inference
import qualified Test.Examples as Examples
import qualified Test.Sweep as Sweep
import qualified Test.Gen as Gen

main :: IO ()
main = defaultMain $ testGroup "imp"
  [ Semiring.tests
  , Diagram.tests
  , DSL.tests
  , Combinators.tests
  , Inference.tests
  , Examples.tests
  , Sweep.tests
  , Gen.tests
  ]
