module Test.BDD (tests) where

import Test.Tasty
import Test.Tasty.HUnit
import Control.Monad.State.Strict (runState)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap

import Imp.BDD
import Imp.BDD.Builder
import Imp.BDD.WMC
import Imp.Semiring

probsOf :: [(VarLabel, Double)] -> IntMap Weight
probsOf probs = IntMap.fromList [ (unVarLabel vl, Prob p) | (vl, p) <- probs ]

probF :: Weight -> (ProbS, ProbS)
probF w = case w of
  Prob p   -> (ProbS (1 - p), ProbS p)
  Knight _ -> error "probF: not used in these tests"

tests :: TestTree
tests = testGroup "BDD"
  [ testCase "newVar creates distinct variables" $ do
      let (((v1, _), (v2, _)), _) = runState ((,) <$> newVar <*> newVar) emptyManager
      v1 /= v2 @? "variables should be distinct"

  , testCase "bddNot is involution" $ do
      let ((v, _), _) = runState newVar emptyManager
      bddNot (bddNot v) @?= v

  , testCase "bddAnd with true" $ do
      let (result, _) = runState (do (v, _) <- newVar; bddAnd v BDDTrue) emptyManager
      let ((v, _), _) = runState newVar emptyManager
      result @?= v

  , testCase "bddAnd with false" $ do
      let (result, _) = runState (do (v, _) <- newVar; bddAnd v BDDFalse) emptyManager
      result @?= BDDFalse

  , testCase "bddOr with false" $ do
      let (result, _) = runState (do (v, _) <- newVar; bddOr v BDDFalse) emptyManager
      let ((v, _), _) = runState newVar emptyManager
      result @?= v

  , testCase "WMC of true = 1" $ do
      let w = wmc probF emptyManager IntMap.empty BDDTrue
      unProb w @?= 1.0

  , testCase "WMC of false = 0" $ do
      let w = wmc probF emptyManager IntMap.empty BDDFalse
      unProb w @?= 0.0

  , testCase "WMC of single variable" $ do
      let ((var, vl), mgr) = runState newVar emptyManager
          w = wmc probF mgr (probsOf [(vl, 0.7)]) var
      abs (unProb w - 0.7) < 1e-10 @? ("expected 0.7, got " ++ show (unProb w))

  , testCase "WMC of AND of two variables" $ do
      let ((result, vl1, vl2), mgr) = runState (do
            (v1, l1) <- newVar
            (v2, l2) <- newVar
            r <- bddAnd v1 v2
            return (r, l1, l2)
            ) emptyManager
          w = wmc probF mgr (probsOf [(vl1, 0.5), (vl2, 0.5)]) result
      abs (unProb w - 0.25) < 1e-10 @? ("expected 0.25, got " ++ show (unProb w))
  ]
