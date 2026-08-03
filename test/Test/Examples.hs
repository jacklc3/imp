-- | Tests the example programs in Imp.Examples.*
module Test.Examples (tests) where

import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Test.Tasty
import Test.Tasty.HUnit
import Test.Util (assertApprox, lookupOr0, roundDist)
import Imp.Inference
import Imp.Examples.Basic as Basic
import Imp.Examples.Ellsberg as E
import Imp.Examples.IMDP as IMDP
import Imp.Examples.Iteration as Iter
import Imp.Examples.Knightian as K
import Imp.Examples.MontyHall as MH
import Imp.Examples.Polytope as P
import Imp.Examples.TwoChild as TC

tests :: TestTree
tests = testGroup "Examples"
  [ testGroup "Basic"
    [ testCase "fairCoin: P(True) = 0.5" $ do
        let dist = preciseMarginal Basic.fairCoin
        assertApprox "P(True)" 0.5 (lookupOr0 True dist)

    , testCase "twoCoins: P(True,True) = 0.25" $ do
        let dist = preciseMarginal Basic.twoCoins
        assertApprox "P(T,T)" 0.25 (lookupOr0 (True, True) dist)
    ]

  , testGroup "Knightian names"
    [ testCase "dependent: line segment, 2 vertices" $ do
        let verts = credalVertices K.dependent
        length verts @?= 2
        sort (map roundDist verts) @?= sort
          [ Map.fromList [(K.Blue, 0.0), (K.Green, 0.0), (K.Red, 1.0)]
          , Map.fromList [(K.Blue, 0.5), (K.Green, 0.5), (K.Red, 0.0)]
          ]

    , testCase "dependent: P(R) in [0, 1]" $ do
        let (lo, hi) = intervalProbability K.dependent (== K.Red)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 1.0 hi

    , testCase "dependent: P(G) in [0, 0.5]" $ do
        let (lo, hi) = intervalProbability K.dependent (== K.Green)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 0.5 hi

    , testCase "independent: quadrilateral, 4 vertices" $ do
        let verts = credalVertices K.independent
        length verts @?= 4
        sort (map roundDist verts) @?= sort
          [ Map.fromList [(K.Blue, 0.0), (K.Green, 0.0), (K.Red, 1.0)]
          , Map.fromList [(K.Blue, 0.5), (K.Green, 0.0), (K.Red, 0.5)]
          , Map.fromList [(K.Blue, 0.0), (K.Green, 0.5), (K.Red, 0.5)]
          , Map.fromList [(K.Blue, 0.5), (K.Green, 0.5), (K.Red, 0.0)]
          ]

    , testCase "independent: P(R) in [0, 1]" $ do
        let (lo, hi) = intervalProbability K.independent (== K.Red)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 1.0 hi

    , testCase "independent: P(G) in [0, 0.5] (same as dependent)" $ do
        let (lo, hi) = intervalProbability K.independent (== K.Green)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 0.5 hi

    , testCase "independent is strictly larger than dependent" $ do
        let verts = credalVertices K.independent
            hasAsymmetric = any (\dist ->
              let g = lookupOr0 K.Green dist
                  b = lookupOr0 K.Blue dist
              in abs (g - b) > 0.01) verts
        hasAsymmetric @? "independent should have vertices where G /= B"
    ]

  , testGroup "MontyHall"
    [ testCase "P(switch wins) in [2/3, 2/3]" $ do
        let (lo, hi) = intervalProbability MH.montyHall (== True)
        assertApprox "lower" (2/3) lo
        assertApprox "upper" (2/3) hi
    ]

  , testGroup "TwoChild"
    [ testCase "P(both boys | at least one) in [0, 1/2]" $ do
        let (lo, hi) = intervalProbability TC.twoChild (== True)
        assertApprox "lower" 0      lo
        assertApprox "upper" (1/2)  hi

    , testCase "credal vertices: P(True) takes values 0 and 1/2" $ do
        let verts = credalVertices TC.twoChild
            probTrue = sort [ lookupOr0 True v | v <- verts ]
        case probTrue of
          [a, b] -> do
            assertApprox "min" 0     a
            assertApprox "max" (1/2) b
          _ -> assertFailure $ "expected 2 vertices, got " ++ show (length verts)
    ]

  , testGroup "Polytope"
    [ testCase "polytope: 4 vertices" $ do
        let verts = credalVertices P.polytope
        length verts @?= 4

    , testCase "polytope: P(R) in [0.2, 0.8]" $ do
        let (lo, hi) = intervalProbability P.polytope (== P.Red)
        assertApprox "lower" 0.2 lo
        assertApprox "upper" 0.8 hi

    , testCase "polytope: all probabilities sum to 1" $ do
        let verts = credalVertices P.polytope
        mapM_ (\dist -> assertApprox "sum" 1.0 (sum dist)) verts

    , testCase "polytope2: 8 vertices" $ do
        let verts = credalVertices P.polytope2
        length verts @?= 8
    ]

  , testGroup "Expectations"
    [ testCase "polytope: E[R-score] bounds" $ do
        let (lo, hi) = intervalExpectation P.polytope
                          (\v -> case v of P.Red -> 1.0; _ -> 0.0)
        assertApprox "lower" 0.2 lo
        assertApprox "upper" 0.8 hi

    , testCase "dependent: E[nonuniform score]" $ do
        let (lo, hi) = intervalExpectation K.dependent
                          (\v -> case v of K.Red -> 1.0; K.Green -> 0.5; K.Blue -> 0.0)
        assertApprox "lower" 0.25 lo
        assertApprox "upper" 1.0 hi
    ]

  , testGroup "Iteration (vertex collapse)"
    [ testCase "walk1: 2 valuations, 2 distinct vertices" $ do
        let verts = credalVertices Iter.walk1
        length verts @?= 2
        length (nub (map roundDist verts)) @?= 2

    , testCase "walk2: 4 valuations, 3 distinct (symmetric collapse)" $ do
        let verts = credalVertices Iter.walk2
        length verts @?= 4
        length (nub (map roundDist verts)) @?= 3

    , testCase "walk3: 8 valuations, 4 distinct (symmetric collapse)" $ do
        let verts = credalVertices Iter.walk3
        length verts @?= 8
        length (nub (map roundDist verts)) @?= 4

    , testCase "walk3Asym: 8 valuations, 8 distinct (asymmetry breaks collapse)" $ do
        let verts = credalVertices Iter.walk3Asym
        length verts @?= 8
        length (nub (map roundDist verts)) @?= 8
    ]

  , testGroup "Ellsberg paradox"
    [ testCase "credal set: 2 vertices (line segment)" $ do
        let verts = credalVertices E.ellsberg
        length verts @?= 2

    , testCase "P(Red) = [1/3, 1/3] (precise)" $ do
        let (lo, hi) = intervalProbability E.ellsberg (== E.Red)
        assertApprox "lower" (1/3) lo
        assertApprox "upper" (1/3) hi

    , testCase "P(Black) = [0, 2/3] (maximally imprecise)" $ do
        let (lo, hi) = intervalProbability E.ellsberg (== E.Black)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" (2/3) hi

    , testCase "P(Black∨Yellow) = [2/3, 2/3] (precise complement)" $ do
        let (lo, hi) = intervalProbability E.ellsberg (\b -> b == E.Black || b == E.Yellow)
        assertApprox "lower" (2/3) lo
        assertApprox "upper" (2/3) hi

    , testCase "ambiguity aversion: known gambles have precise expectations" $ do
        let (loR, hiR) = intervalExpectation E.ellsberg
                           (\b -> if b == E.Red then 1.0 else 0.0)
        assertApprox "I lower" (1/3) loR
        assertApprox "I upper" (1/3) hiR
        let (loBY, hiBY) = intervalExpectation E.ellsberg
                             (\b -> if b == E.Black || b == E.Yellow then 1.0 else 0.0)
        assertApprox "IV lower" (2/3) loBY
        assertApprox "IV upper" (2/3) hiBY
    ]

  , testGroup "Interval MDP (robot)"
    [ testCase "simpleRobot: 4 valuations, 3 distinct" $ do
        let verts = credalVertices IMDP.simpleRobot
        length verts @?= 4
        length (nub (map roundDist verts)) @?= 3

    , testCase "simpleRobot3: 8 valuations, 4 distinct" $ do
        let verts = credalVertices IMDP.simpleRobot3
        length verts @?= 8
        length (nub (map roundDist verts)) @?= 4

    , testCase "simpleRobot: P(reach goal) in [0.36, 0.81]" $ do
        let (lo, hi) = intervalProbability IMDP.simpleRobot (== IMDP.P2)
        assertApprox "lower" 0.36 lo
        assertApprox "upper" 0.81 hi

    , testCase "simpleRobot3: E[position] bounds" $ do
        let (lo, hi) = intervalExpectation IMDP.simpleRobot3
                          (\v -> case v of IMDP.P0 -> 0; IMDP.P1 -> 1; IMDP.P2 -> 2)
        lo < hi @? "lower expectation < upper expectation"
        lo > 0.5 @? "lower expectation > 0.5 (robot makes some progress)"
        hi < 2.0 @? "upper expectation < 2 (not certain to reach goal)"
    ]

  , testGroup "Compositional robot (tag)"
    [ testCase "complexRobot: 16 valuations (2^4 Knightian choices)" $ do
        let verts = credalVertices IMDP.complexRobot
        length verts @?= 16

    , testCase "complexRobot: all probabilities sum to 1" $ do
        let verts = credalVertices IMDP.complexRobot
        mapM_ (\dist -> assertApprox "sum" 1.0 (sum dist)) verts

    , testCase "complexRobot: P(reach goal) bounds via intervalProbability" $ do
        let (lo, hi) = intervalProbability IMDP.complexRobot (== IMDP.P2)
        lo >= 0.0 @? "lower >= 0"
        hi <= 1.0 @? "upper <= 1"
        lo < hi   @? "nontrivial bounds"

    , testCase "complexRobot: enumeration matches symbolic backend" $ do
        let (lo1, hi1) = intervalProbability IMDP.complexRobot (== IMDP.P2)
            (lo2, hi2) = intervalProbabilitySymbolic IMDP.complexRobot (== IMDP.P2)
        assertApprox "lower" lo1 lo2
        assertApprox "upper" hi1 hi2

    , testCase "complexRobot: exact marginal bounds from P0" $ do
        let m = marginal IMDP.complexRobot
        mapM_ (\(v, (elo, ehi)) -> do
                  let (lo, hi) = Map.findWithDefault (0, 0) v m
                  assertApprox ("lower " ++ show v) elo lo
                  assertApprox ("upper " ++ show v) ehi hi)
              [ (IMDP.P0, (0.04,  0.3))
              , (IMDP.P1, (0.288, 0.5))
              , (IMDP.P2, (0.25,  0.64)) ]
    ]
  ]
