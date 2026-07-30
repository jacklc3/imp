module Main where

import Test.Tasty
import qualified Test.BDD as BDD
import qualified Test.Inference as Inference
import qualified Test.Examples as Examples

main :: IO ()
main = defaultMain $ testGroup "imp"
  [ BDD.tests
  , Inference.tests
  , Examples.tests
  ]
