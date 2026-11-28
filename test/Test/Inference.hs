-- | Behaviour of the inference backends on minimal inline programs, plus
--   cross-backend agreement.  Example-program facts live in Test.Examples.
{-# LANGUAGE QualifiedDo #-}
module Test.Inference (tests) where

import Prelude hiding (return, (>>=), (>>), flip)
import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import Test.Tasty
import Test.Tasty.HUnit
import Test.Util (assertApprox, assertBounds, assertDist, assertMap, assertNoFeasible, evalPoly)
import qualified Imp.DSL as Imp
import Imp.DSL (Imp, flip, knight, observe)
import Imp.DSL.Combinators (GenNames, knightN)
import Imp.Diagram.Compile (Compiled(..), compile)
import Imp.Inference
import Imp.Examples.Ellsberg as E
import Imp.Examples.IMDP as IMDP
import Imp.Examples.Knightian as K
import Imp.Examples.MontyHall as MH
import Imp.Examples.Polytope as P
import Imp.Examples.TwoChild as TC

andCoins :: Imp '[] Bool
andCoins = Imp.do
  a <- flip 0.5
  b <- flip 0.5
  Imp.return (a && b)

-- | A flip widened by a Knightian choice.
orKnight :: Imp '["k"] Bool
orKnight = Imp.do
  a <- flip 0.5
  k <- knight @"k"
  Imp.return (a || k)

-- | Conditioning on a Knightian choice.
observedKnight :: Imp '["k"] Bool
observedKnight = Imp.do
  k <- knight @"k"
  observe k
  Imp.return k

-- | Conditioning and widening by a Knightian choice.
observedOr :: Imp '["k"] Bool
observedOr = Imp.do
  k <- knight @"k"
  h <- flip 0.5
  observe (k || h)
  Imp.return h

-- | Evidence satisfiable only via a rare fault.  A feasibility threshold
--   scaled too loosely discards a genuinely feasible corner.
rareFault :: Imp (GenNames 4 "s") Bool
rareFault = Imp.do
  ss <- knightN @4 @"s"
  f  <- flip 1e-18
  observe (not (or ss) || f)
  Imp.return (or ss)

-- | Empty credal set.
infeasible :: Imp '[] Bool
infeasible = Imp.do
  h <- flip 0.5
  observe (h && not h)
  Imp.return h

-- | Mixed-sign reward.
reward :: Position -> Double
reward v = case v of IMDP.P2 -> 10; IMDP.P1 -> -1; _ -> 0

-- | At every corner, the polynomials give enumeration's distribution, and the
--   evidence polynomial vanishes where the corner is infeasible.
agree :: (Ord a, Show a) => String -> Imp g a -> Assertion
agree label prog = do
  let c = compile prog
      (counts, total) = marginalPolynomials prog
      names = Map.keys (cKnights c)
  forM_ (map (Map.fromList . zip names) (mapM (const [False, True]) names)) $ \corner -> do
    let at = evalPoly ((\b -> if b then 1 else 0) <$> corner)
        tag = label ++ " " ++ show (Map.toList corner)
    case cornerMarginal prog corner of
      Nothing -> assertApprox (tag ++ " evidence") 0 (at total)
      Just d  -> assertDist tag (Map.toList d) ((/ at total) . at <$> counts)

-- | Assert a polynomial's coefficients, by the branches of each monomial.
assertPoly :: String -> [([(String, Bool)], Double)] -> Polynomial -> Assertion
assertPoly label expected = assertDist label [ (Map.fromList m, x) | (m, x) <- expected ]

tests :: TestTree
tests = testGroup "Inference"
  [ testGroup "Precise"
    [ testCase "fair coin" $
        assertDist "flip 0.5" [(False, 0.5), (True, 0.5)] (preciseMarginal (flip 0.5))

    , testCase "biased coin" $
        assertDist "flip 0.7" [(False, 0.3), (True, 0.7)] (preciseMarginal (flip 0.7))

    , testCase "AND of two fair coins" $
        assertDist "and" [(False, 0.75), (True, 0.25)] (preciseMarginal andCoins)
    ]

  , testGroup "Exact bounds"
    [ testCase "no Knightian vars: bounds collapse to a point" $ do
        assertBounds "P(flip 0.5)" (0.5, 0.5) (intervalProbability (flip 0.5) id)
        assertBounds "P(flip 0.7)" (0.7, 0.7) (intervalProbability (flip 0.7) id)
        assertBounds "P(and)" (0.25, 0.25) (intervalProbability andCoins id)

    , testCase "flip OR knight: P(True) = [0.5, 1]" $
        assertBounds "P" (0.5, 1.0) (intervalProbability orKnight id)

    , testCase "expectation of a scaled indicator" $
        assertBounds "E" (6.0, 6.0)
          (intervalExpectation (flip 0.6) (\b -> if b then 10.0 else 0.0))

    , testCase "conditioning can make a Knightian valuation infeasible" $ do
        assertMap "marginal" [(False, (0, 0)), (True, (1, 1))] (marginal observedKnight)
        length (credalVertices observedKnight) @?= 1

    , testCase "observedOr: P(True) = [0.5, 1]" $
        assertBounds "P" (0.5, 1.0) (intervalProbability observedOr id)
    ]

  , testGroup "Symbolic"
    [ testCase "no Knightian: constant polynomials" $ do
        let (counts, total) = marginalPolynomials (flip 0.7)
        assertPoly "True" [([], 0.7)] (counts Map.! True)
        assertPoly "False" [([], 0.3)] (counts Map.! False)
        assertPoly "evidence" [([], 1)] total

    , testCase "ellsberg: Black = 2/3 split, Yellow = 2/3 (1 - split)" $ do
        let (counts, total) = marginalPolynomials E.ellsberg
        assertPoly "Red" [([], 1/3)] (counts Map.! E.Red)
        assertPoly "Black" [([("split", True)], 2/3)] (counts Map.! E.Black)
        assertPoly "Yellow" [([("split", False)], 2/3)] (counts Map.! E.Yellow)
        assertPoly "evidence"
          [([], 1/3), ([("split", False)], 2/3), ([("split", True)], 2/3)] total

    , testCase "dependent: one shared parameter" $ do
        let (counts, _) = marginalPolynomials K.dependent
        assertPoly "Red" [([("a1", True)], 1)] (counts Map.! K.Red)
        assertPoly "Green" [([("a1", False)], 0.5)] (counts Map.! K.Green)

    , testCase "montyHall: the host bias drops out" $ do
        let (counts, _) = marginalPolynomials MH.montyHall
        assertPoly "switch wins" [([], 2/3)] (counts Map.! True)

    , testCase "twoChild: the evidence polynomial depends on the parameter" $ do
        let (counts, total) = marginalPolynomials TC.twoChild
        assertPoly "both boys" [([("alien", True)], 0.5)] (counts Map.! True)
        assertPoly "evidence" [([("alien", False)], 0.5), ([("alien", True)], 1)] total
    ]

  , testGroup "Polynomials match enumeration at every corner"
    [ testCase "dependent" $ agree "dependent" K.dependent
    , testCase "complexRobot" $ agree "complexRobot" IMDP.complexRobot
    , testCase "polytope2" $ agree "polytope2" P.polytope2
    , testCase "montyHall" $ agree "montyHall" MH.montyHall
    , testCase "twoChild (observe)" $ agree "twoChild" TC.twoChild
    , testCase "observedKnight (an infeasible corner)" $ agree "observedKnight" observedKnight
    , testCase "observedOr (non-constant denominator)" $ agree "observedOr" observedOr
    , testCase "rareFault (a feasible corner with tiny evidence)" $ agree "rareFault" rareFault
    ]

  , testGroup "Gradient optimization"
    [ testCase "complexRobot: ascent on P(P2) reaches the exact upper bound" $ do
        let (weights, prob) = optimizeProbability IMDP.complexRobot (== IMDP.P2) 200 0.1
        -- move*.b has zero gradient once move*.f is 1, so it keeps its 0.5 init.
        weights @?= Map.fromList
          [("move1.b", 0.5), ("move1.f", 1.0), ("move2.b", 0.5), ("move2.f", 1.0)]
        assertApprox "P(P2)" 0.64 prob
        assertApprox "= exact upper" prob
          (snd (intervalProbability IMDP.complexRobot (== IMDP.P2)))

    , testCase "complexRobot: ascent on the reward prefers backing off P1" $ do
        let (weights, val) = optimizeExpectation IMDP.complexRobot reward 200 0.1
        weights @?= Map.fromList
          [("move1.b", 0.5), ("move1.f", 1.0), ("move2.b", 1.0), ("move2.f", 1.0)]
        assertApprox "E[reward]" 6.112 val
        assertApprox "= exact upper" (snd (intervalExpectation IMDP.complexRobot reward)) val

    , testCase "complexRobot: descent is not a mirror of ascent" $ do
        let (weights, val) = optimizeExpectation IMDP.complexRobot reward 200 (-0.1)
        weights @?= Map.fromList
          [("move1.b", 0.5), ("move1.f", 0.0), ("move2.b", 0.0), ("move2.f", 0.0)]
        assertApprox "E[reward]" 2.0 val
        assertApprox "= exact lower" (fst (intervalExpectation IMDP.complexRobot reward)) val

    , testCase "ellsberg: P(Red) is precise, so ascent cannot move it" $ do
        let (weights, prob) = optimizeProbability E.ellsberg (== E.Red) 200 0.1
        weights @?= Map.fromList [("split", 0.5)]
        assertApprox "P(Red)" (1/3) prob

    , testCase "ellsberg: E[bet Red] is precise too" $
        assertApprox "E" (1/3)
          (snd (optimizeExpectation E.ellsberg
                  (\b -> if b == E.Red then 1 else 0) 200 0.1))

    , testCase "conditioning: iterates stay inside the credal set" $ do
        assertApprox "ascent" 1.0 (snd (optimizeProbability observedOr id 200 0.1))
        assertApprox "descent" 0.5 (snd (optimizeProbability observedOr id 200 (-0.1)))
        let (lo, hi) = intervalProbability observedOr id
        assertBounds "exact" (0.5, 1.0) (lo, hi)

    , testCase "one ascent step moves by the exact gradient" $ do
        -- P(h | k or h) = 1/(1 + p_k), so the derivative at 0.5 is -4/9.
        let (weights, prob) = optimizeProbability observedOr id 1 1.0
        assertApprox "weight" (0.5 - 4/9) (weights Map.! "k")
        assertApprox "P" (18/19) prob

    , testCase "no Knightian vars: empty weights and the exact value" $ do
        let (weights, prob) = optimizeProbability (flip 0.6) id 100 0.1
        weights @?= Map.empty
        assertApprox "prob" 0.6 prob
        let (weights', val) = optimizeExpectation (flip 0.6) (\b -> if b then 10 else 0) 100 0.1
        weights' @?= Map.empty
        assertApprox "E[f]" 6.0 val
    ]

  , testGroup "Empty credal set"
    [ testCase "credalVertices is empty rather than an error" $
        credalVertices infeasible @?= []

    , testCase "the evidence polynomial is zero rather than an error" $
        snd (marginalPolynomials infeasible) @?= Map.empty

    , testCase "every bound-producing entry point throws" $ do
        assertNoFeasible "preciseMarginal" (preciseMarginal infeasible)
        assertNoFeasible "marginal" (marginal infeasible)
        assertNoFeasible "intervalProbability" (intervalProbability infeasible id)
        assertNoFeasible "intervalExpectation"
          (intervalExpectation infeasible (\b -> if b then 1 else 0))
        assertNoFeasible "optimizeProbability" (optimizeProbability infeasible id 100 0.1)
        assertNoFeasible "optimizeExpectation"
          (optimizeExpectation infeasible (\b -> if b then 1 else 0) 100 0.1)
    ]
  ]

