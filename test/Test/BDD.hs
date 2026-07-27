module Test.BDD (tests) where

import Test.Tasty
import Test.Tasty.HUnit

import Imp.BDD
import Imp.BDD.Builder
import Imp.BDD.WMC
import Imp.Semiring

tests :: TestTree
tests = testGroup "BDD"
  [ testCase "true/false constants" $ do
      let (result, _mgr) = runBDDM (return (BDDTrue, BDDFalse)) emptyManager
      fst result @?= BDDTrue
      snd result @?= BDDFalse

  , testCase "newVar creates distinct variables" $ do
      let (((v1, _), (v2, _)), _) = runBDDM ((,) <$> newVar <*> newVar) emptyManager
      v1 /= v2 @? "variables should be distinct"

  , testCase "bddNot is involution" $ do
      let ((v, _), _) = runBDDM newVar emptyManager
      bddNot (bddNot v) @?= v

  , testCase "bddAnd with true" $ do
      let (result, _) = runBDDM (do (v, _) <- newVar; bddAnd v BDDTrue) emptyManager
      let ((v, _), _) = runBDDM newVar emptyManager
      result @?= v

  , testCase "bddAnd with false" $ do
      let (result, _) = runBDDM (do (v, _) <- newVar; bddAnd v BDDFalse) emptyManager
      result @?= BDDFalse

  , testCase "bddOr with false" $ do
      let (result, _) = runBDDM (do (v, _) <- newVar; bddOr v BDDFalse) emptyManager
      let ((v, _), _) = runBDDM newVar emptyManager
      result @?= v

  , testCase "WMC of true = 1" $ do
      let w = wmc emptyManager emptyWeights BDDTrue
      getReal w @?= 1.0

  , testCase "WMC of false = 0" $ do
      let w = wmc emptyManager emptyWeights BDDFalse
      getReal w @?= 0.0

  , testCase "WMC of single variable" $ do
      let ((var, vl), mgr) = runBDDM newVar emptyManager
          params = setWeight vl (RealS 0.3, RealS 0.7) emptyWeights
          w = wmc mgr params var
      abs (getReal w - 0.7) < 1e-10 @? ("expected 0.7, got " ++ show (getReal w))

  , testCase "WMC of AND of two variables" $ do
      let ((result, vl1, vl2), mgr) = runBDDM (do
            (v1, l1) <- newVar
            (v2, l2) <- newVar
            r <- bddAnd v1 v2
            return (r, l1, l2)
            ) emptyManager
          params = setWeight vl1 (RealS 0.5, RealS 0.5)
                 $ setWeight vl2 (RealS 0.5, RealS 0.5) emptyWeights
          w = wmc mgr params result
      abs (getReal w - 0.25) < 1e-10 @? ("expected 0.25, got " ++ show (getReal w))
  ]
