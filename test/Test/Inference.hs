-- | Test.Inference: behavior of the inference API and its backends on
--   minimal inline programs, plus cross-backend agreement. Facts about the example programs in Imp.Examples.* live in Test.Examples instead.
{-# LANGUAGE QualifiedDo #-}
module Test.Inference (tests) where

import Prelude hiding (return, (>>=), (>>), flip)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Util (assertApprox)
import qualified Imp.DSL as Imp
import Imp.DSL (Imp, flip, knight)
import Imp.Inference
import Imp.Examples.Knightian as K
import Imp.Examples.Ellsberg as E
import Imp.Examples.IMDP as IMDP
import Imp.Examples.MontyHall as MH
import Imp.Examples.Polytope as P

tests :: TestTree
tests = testGroup "Inference"
  [ testGroup "Precise"
    [ testCase "fair coin: P(True) = 0.5" $ do
        let dist = preciseMarginal (flip 0.5)
        case lookup True dist of
          Just p -> abs (p - 0.5) < 1e-10 @? ("expected 0.5, got " ++ show p)
          Nothing -> assertFailure "True not in distribution"

    , testCase "biased coin: P(True) = 0.7" $ do
        let dist = preciseMarginal (flip 0.7)
        case lookup True dist of
          Just p -> abs (p - 0.7) < 1e-10 @? ("expected 0.7, got " ++ show p)
          Nothing -> assertFailure "True not in distribution"

    , testCase "AND of two fair coins: P(True) = 0.25" $ do
        let prog :: Imp '[] Bool
            prog = Imp.do
              a <- flip 0.5
              b <- flip 0.5
              Imp.return (a && b)
        let dist = preciseMarginal prog
        case lookup True dist of
          Just p -> abs (p - 0.25) < 1e-10 @? ("expected 0.25, got " ++ show p)
          Nothing -> assertFailure "True not in distribution"
    ]

  , testGroup "Interval probability"
    [ testGroup "No Knightian vars"
      [ testCase "fair coin: P(True) = [0.5, 0.5]" $ do
          let (lo, hi) = intervalProbability (flip 0.5) (== True)
          assertApprox "lower" 0.5 lo
          assertApprox "upper" 0.5 hi

      , testCase "biased coin: P(True) = [0.7, 0.7]" $ do
          let (lo, hi) = intervalProbability (flip 0.7) (== True)
          assertApprox "lower" 0.7 lo
          assertApprox "upper" 0.7 hi

      , testCase "AND of two coins: P(True) = [0.25, 0.25]" $ do
          let prog :: Imp '[] Bool
              prog = Imp.do
                a <- flip 0.5
                b <- flip 0.5
                Imp.return (a && b)
          let (lo, hi) = intervalProbability prog (== True)
          assertApprox "lower" 0.25 lo
          assertApprox "upper" 0.25 hi
      ]

    , testGroup "With Knightian vars"
      [ testCase "knightian coin: P(True) = [0, 1]" $ do
          let (lo, hi) = intervalProbability K.knightianCoin (== True)
          assertApprox "lower" 0.0 lo
          assertApprox "upper" 1.0 hi

      , testCase "flip + knight OR: P(True) = [0.5, 1]" $ do
          let prog :: Imp '["k"] Bool
              prog = Imp.do
                a <- flip 0.5
                k <- knight @"k"
                Imp.return (a || k)
          let (lo, hi) = intervalProbability prog (== True)
          assertApprox "lower" 0.5 lo
          assertApprox "upper" 1.0 hi

      , testCase "pureKnightian: P(True) = [0, 1]" $ do
          let (lo, hi) = intervalProbability K.pureKnightian (== True)
          assertApprox "lower" 0.0 lo
          assertApprox "upper" 1.0 hi
      ]

    , testGroup "Interval expectation"
      [ testCase "no Knightian: E[f] is exact" $ do
          let prog :: Imp '[] Bool
              prog = flip 0.6
              score b = if b then 10.0 else 0.0
          let (lo, hi) = intervalExpectation prog score
          assertApprox "lower" 6.0 lo
          assertApprox "upper" 6.0 hi
      ]
    ]

  -- The *Approx family is a sound outer approximation: its bounds must
  -- always CONTAIN the exact bounds (they may be looser, never tighter).
  , testGroup "Approximate (sound outer bounds)"
    [ testCase "marginalApprox contains exact marginal bounds (robotTagged2)" $ do
        let exact  = marginal IMDP.robotTagged2
            approx = marginalApprox IMDP.robotTagged2
        length approx @?= length exact
        mapM_ (\((v, elo, ehi), (v', alo, ahi)) -> do
                  v' @?= v
                  alo <= elo + 1e-9 @?
                    ("approx lo " ++ show alo ++ " > exact lo " ++ show elo
                     ++ " for " ++ show v)
                  ahi >= ehi - 1e-9 @?
                    ("approx hi " ++ show ahi ++ " < exact hi " ++ show ehi
                     ++ " for " ++ show v))
              (zip exact approx)

    , testCase "intervalProbabilityApprox contains exact bounds (robotTagged2 goal)" $ do
        let (elo, ehi) = intervalProbability IMDP.robotTagged2 (== K.B)
            (alo, ahi) = intervalProbabilityApprox IMDP.robotTagged2 (== K.B)
        alo <= elo + 1e-9 @? ("approx lo " ++ show alo ++ " > exact lo " ++ show elo)
        ahi >= ehi - 1e-9 @? ("approx hi " ++ show ahi ++ " < exact hi " ++ show ehi)

    , testCase "intervalExpectationApprox contains exact bounds (mixed-sign reward)" $ do
        let reward v = case v of K.B -> 10; K.G -> -1; _ -> 0
            (elo, ehi) = intervalExpectation IMDP.robotTagged2 reward
            (alo, ahi) = intervalExpectationApprox IMDP.robotTagged2 reward
        alo <= elo + 1e-9 @? ("approx lo " ++ show alo ++ " > exact lo " ++ show elo)
        ahi >= ehi - 1e-9 @? ("approx hi " ++ show ahi ++ " < exact hi " ++ show ehi)

    , testCase "intervalExpectationApprox: no Knightian vars is exact" $ do
        let (lo, hi) = intervalExpectationApprox (flip 0.6) (\b -> if b then 10.0 else 0.0)
        assertApprox "lower" 6.0 lo
        assertApprox "upper" 6.0 hi
    ]

  , testGroup "Credal optimization"
    [ testGroup "Probability (indicator scoring)"
      [ testCase "boolInterval: ascent finds upper bound P(True) = 0.7" $ do
          let (weights, prob) = credalOptimizeProbability P.boolInterval (== True) 200 0.1
          length weights @?= 1
          let (_, exactHi) = intervalProbability P.boolInterval (== True)
          abs (prob - exactHi) < 0.01 @?
            ("expected prob ~" ++ show exactHi ++ ", got " ++ show prob)

      , testCase "boolInterval: descent finds lower bound P(True) = 0.3" $ do
          let (_weights, prob) = credalOptimizeProbability P.boolInterval (== True) 200 (-0.1)
          let (exactLo, _) = intervalProbability P.boolInterval (== True)
          abs (prob - exactLo) < 0.01 @?
            ("expected prob ~" ++ show exactLo ++ ", got " ++ show prob)

      , testCase "knightian coin: ascent converges to P(True) ≈ 1" $ do
          let (weights, prob) = credalOptimizeProbability K.knightianCoin (== True) 200 0.1
          length weights @?= 1
          prob > 0.99 @? ("expected prob ~1, got " ++ show prob)

      , testCase "knightian coin: descent converges to P(True) ≈ 0" $ do
          let (weights, prob) = credalOptimizeProbability K.knightianCoin (== True) 200 (-0.1)
          length weights @?= 1
          prob < 0.01 @? ("expected prob ~0, got " ++ show prob)

      , testCase "ellsberg: ascent on P(Red) stays at 1/3" $ do
          let (_weights, prob) = credalOptimizeProbability E.ellsberg (== E.Red) 200 0.1
          assertApprox "P(Red)" (1/3) prob

      , testCase "robotTagged2: ascent finds prob within credal set bounds" $ do
          let (weights, prob) = credalOptimizeProbability IMDP.robotTagged2 (== K.B) 200 0.1
          length weights @?= 4
          let (lo, hi) = intervalProbability IMDP.robotTagged2 (== K.B)
          prob >= lo - 0.01 @?
            ("prob " ++ show prob ++ " below lower bound " ++ show lo)
          prob <= hi + 0.01 @?
            ("prob " ++ show prob ++ " above upper bound " ++ show hi)
          prob > (lo + hi) / 2 @?
            ("ascent should find prob above midpoint, got " ++ show prob)

      , testCase "no Knightian vars: returns empty names and exact prob" $ do
          let (weights, prob) = credalOptimizeProbability (flip 0.6) (== True) 100 0.1
          length weights @?= 0
          assertApprox "prob" 0.6 prob
      ]

    , testGroup "Expectation (real-valued scoring)"
      [ testCase "robotTagged2: maximize reward (goal=+10, P1=-1, P0=0)" $ do
          let reward v = case v of K.B -> 10; K.G -> -1; _ -> 0
          let (weights, val) = credalOptimizeExpectation IMDP.robotTagged2 reward 200 0.1
          length weights @?= 4
          -- Compare with exact expectation bounds
          let (_, exactHi) = intervalExpectation IMDP.robotTagged2 reward
          abs (val - exactHi) < 0.1 @?
            ("expected val ~" ++ show exactHi ++ ", got " ++ show val)

      , testCase "robotTagged2: minimize reward (descent)" $ do
          let reward v = case v of K.B -> 10; K.G -> -1; _ -> 0
          let (_weights, val) = credalOptimizeExpectation IMDP.robotTagged2 reward 200 (-0.1)
          let (exactLo, _) = intervalExpectation IMDP.robotTagged2 reward
          abs (val - exactLo) < 0.1 @?
            ("expected val ~" ++ show exactLo ++ ", got " ++ show val)

      , testCase "ellsberg: maximize E[bet Red] stays at 1/3" $ do
          let betRed b = if b == E.Red then 1 else 0
          let (_weights, val) = credalOptimizeExpectation E.ellsberg betRed 200 0.1
          assertApprox "E[bet Red]" (1/3) val

      , testCase "no Knightian vars: E[f] is exact" $ do
          let scoreBool b = if b then 10 else 0
          let (weights, val) = credalOptimizeExpectation (flip 0.6) scoreBool 100 0.1
          length weights @?= 0
          assertApprox "E[f]" 6.0 val
      ]
    ]

  , testGroup "Symbolic (exact, branch-and-bound)"
    [ testCase "no Knightian: P(True) = [0.7, 0.7]" $ do
        let (lo, hi) = intervalProbabilitySymbolic (flip 0.7) (== True)
        assertApprox "lower" 0.7 lo
        assertApprox "upper" 0.7 hi

    , testCase "knightian coin: P(True) = [0, 1]" $ do
        let (lo, hi) = intervalProbabilitySymbolic K.knightianCoin (== True)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 1.0 hi

    , testCase "boolInterval: P(True) = [0.3, 0.7]" $ do
        let (lo, hi) = intervalProbabilitySymbolic P.boolInterval (== True)
        assertApprox "lower" 0.3 lo
        assertApprox "upper" 0.7 hi

    , testCase "dependent P(G) = [0, 0.5]" $ do
        let (lo, hi) = intervalProbabilitySymbolic K.dependent (== K.G)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 0.5 hi

    , testCase "ellsberg P(Red) = [1/3, 1/3]" $ do
        let (lo, hi) = intervalProbabilitySymbolic E.ellsberg (== E.Red)
        assertApprox "lower" (1/3) lo
        assertApprox "upper" (1/3) hi

    , testCase "ellsberg P(Black) = [0, 2/3]" $ do
        let (lo, hi) = intervalProbabilitySymbolic E.ellsberg (== E.Black)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" (2/3) hi

    , testCase "montyHall: P(switch wins) = [2/3, 2/3]" $ do
        let (lo, hi) = intervalProbabilitySymbolic MH.montyHall (== True)
        assertApprox "lower" (2/3) lo
        assertApprox "upper" (2/3) hi

    , testCase "polytope P(R) = [0.2, 0.8]" $ do
        let (lo, hi) = intervalProbabilitySymbolic P.polytope (== K.R)
        assertApprox "lower" 0.2 lo
        assertApprox "upper" 0.8 hi

    , testCase "matches enumeration on dependent marginals" $ do
        let sym  = marginalSymbolic K.dependent
            enum = marginal K.dependent
        length sym @?= length enum
        mapM_ (\((v, slo, shi), (_, elo, ehi)) -> do
                  assertApprox ("lo " ++ show v) elo slo
                  assertApprox ("hi " ++ show v) ehi shi)
              (zip sym enum)

    , testCase "at least as tight as interval approx (ellsberg Black)" $ do
        let (slo, shi) = intervalProbabilitySymbolic E.ellsberg (== E.Black)
            (alo, ahi) = intervalProbabilityApprox E.ellsberg (== E.Black)
        slo >= alo - 1e-9 @? ("symbolic lo " ++ show slo ++ " < approx lo " ++ show alo)
        shi <= ahi + 1e-9 @? ("symbolic hi " ++ show shi ++ " > approx hi " ++ show ahi)

    , testCase "expectation: ellsberg E[bet Red] = [1/3, 1/3]" $ do
        let (lo, hi) = intervalExpectationSymbolic E.ellsberg
                          (\b -> if b == E.Red then 1.0 else 0.0)
        assertApprox "lower" (1/3) lo
        assertApprox "upper" (1/3) hi

    , testCase "expectation: no Knightian is exact" $ do
        let (lo, hi) = intervalExpectationSymbolic (flip 0.6) (\b -> if b then 10 else 0)
        assertApprox "lower" 6.0 lo
        assertApprox "upper" 6.0 hi
    ]
  ]

