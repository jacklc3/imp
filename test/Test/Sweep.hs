{-# LANGUAGE GADTs #-}
{-# LANGUAGE QualifiedDo #-}
-- | The joint diagram and the sweep backend: acceptance checks against
--   enumeration, width measurements, and known-answer regressions.
module Test.Sweep (tests) where

import Prelude hiding (return, (>>=), (>>), flip)
import Data.Bits (bit, testBit)
import Data.Bool (bool)
import qualified Data.List as L
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)
import GHC.TypeLits (SomeSymbol(..), someSymbolVal)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Util (assertBounds, assertNoFeasible, roundDist)

import qualified Imp.DSL as Imp
import Imp.DSL (Imp(..), flip, knight, observe)
import qualified Data.IntMap.Strict as IntMap
import Imp.Diagram.Compile (Compiled(..), compile, knightWidths)
import Imp.Diagram.WMC (Weight(..), wmcMarginal)
import Imp.Inference
import Imp.Semiring
import Test.Gen (SomeImp(..), someBranch, ellsbergN)
import Imp.Examples.Ellsberg as E
import Imp.Examples.IMDP as IMDP
import Imp.Examples.Knightian as K
import Imp.Examples.MontyHall as MH
import Imp.Examples.Polytope as P
import Imp.Examples.TwoChild as TC

-- | The regression score for 'K.dependent': exact bounds are [0, 0], which
--   no per-world method can see.
depScore :: K.Three -> Double
depScore v = case v of K.Red -> 0; K.Green -> 10; K.Blue -> -10

-- | Road-crossing score: safe on either side, exposed on the road.
crossScore :: Position -> Double
crossScore v = case v of IMDP.P0 -> 10; IMDP.P1 -> -1; IMDP.P2 -> 10

-- | Mixed-sign reward, as in Test.Inference.
reward :: Position -> Double
reward v = case v of IMDP.P2 -> 10; IMDP.P1 -> -1; _ -> 0

-- | Conditioning and widening by a Knightian choice.
observedOr :: Imp '["k"] Bool
observedOr = Imp.do
  k <- knight @"k"
  h <- flip 0.5
  observe (k || h)
  Imp.return h

-- | Empty credal set.
infeasible :: Imp '[] Bool
infeasible = Imp.do
  h <- flip 0.5
  observe (h && not h)
  Imp.return h

-- | Evidence satisfiable only via a rare fault, runtime analogue of
--   Test.Inference's @rareFault@: outcome 1 needs some Knightian stop and
--   the @1e-18@ fault flip.
rareFaultChain :: SomeImp Int
rareFaultChain = go (1 :: Int)
  where
    go k | k > 4     = SomeImp (ImpReturn 0)
         | otherwise = case someSymbolVal ("s" ++ show k) of
             SomeSymbol proxy -> someBranch (ImpKnight proxy) faulty (go (k + 1))
    faulty = someBranch (ImpFlip 1e-18) (SomeImp (ImpReturn 1)) rejectLeaf
    rejectLeaf = SomeImp (ImpBind (ImpObserve False) (\_ -> ImpReturn 0))

-- | Every Knightian corner of the given names.
allCorners :: [String] -> [Map.Map String Bool]
allCorners names = map (Map.fromList . zip names) (mapM (const [False, True]) names)

-- | Phase 1 acceptance: the joint diagram evaluated at every corner
--   reproduces the per-world 'credalVertices' exactly.
assertJoint :: (Ord a, Show a) => Imp g a -> Assertion
assertJoint prog = do
  let j = compile prog
      dists = mapMaybe (cornerMarginal j) (allCorners (Map.keys (cKnights j)))
  L.sort (map roundDist dists) @?= L.sort (map roundDist (credalVertices prog))

-- | Sweep bounds must match the enumeration oracle.
agreeSweep :: Ord a => String -> Imp g a -> (a -> Double) -> Assertion
agreeSweep label prog score =
  assertBounds label (intervalExpectation prog score)
                     (intervalExpectationSweep prog score)

-- | The corners returned by the sweep must denote real credal vertices.
assertCornersAreVertices :: (Ord a, Show a) => String -> Imp g a -> (a -> Double)
                         -> Assertion
assertCornersAreVertices label prog score = do
  let j = compile prog
      (cLo, cHi) = sweepCorners (sweepExpectation prog score)
      verts = map roundDist (credalVertices prog)
      check side c = case cornerMarginal j c of
        Nothing -> assertFailure (label ++ " " ++ side ++ ": infeasible corner")
        Just d  -> roundDist d `elem` verts @?
                     (label ++ " " ++ side ++ ": corner is not a credal vertex")
  check "lower" cLo
  check "upper" cHi

-- ---------------------------------------------------------------------------
-- Width measurements, reported rather than asserted
-- ---------------------------------------------------------------------------

-- | A model's measured widths as @name=width@, starring those above 1.
--   Reported next to the test name so a change in the compiler's sharing
--   shows up in the test log, not only in a failing equality.
widthsOf :: Ord a => Imp g a -> IO String
widthsOf prog =
  pure (unwords [ k ++ "=" ++ show w ++ (if w > 1 then "*" else "")
                | (k, w) <- Map.toList (knightWidths (compile prog)) ])

-- ---------------------------------------------------------------------------
-- Independent cross-check: Dinkelbach on the symbolic polynomials
-- ---------------------------------------------------------------------------

-- | Dinkelbach iteration run directly on the N and D polynomials from the
--   polynomial semiring, with corner enumeration as the inner optimiser.
--   Shares no code with the sweep backend beyond 'compile'.
polyDinkelbach :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
polyDinkelbach prog score =
  let c = compile prog
      polyW w = case w of
        Prob p   -> (PolyS (Map.singleton 0 (1 - p)), PolyS (Map.singleton 0 p))
        Knight i -> ( PolyS (Map.singleton (bit (2 * i)) 1)
                    , PolyS (Map.singleton (bit (2 * i + 1)) 1) )
      counts = wmcMarginal polyW (cManager c) (cWeights c) (cRoot c)
      num = sumS [ PolyS (Map.singleton 0 (score (cOutcomes c Map.! i))) .*. p
                 | (i, p) <- Map.toList counts ]
      den = sumS (Map.elems counts)
      ks  = [ i | (_, Knight i) <- IntMap.toList (cWeights c) ]
      eval bs (PolyS m) = sum [ x | (mask, x) <- Map.toList m, ok mask ]
        where ok mask = and [ (not (testBit mask (2 * i)) || not b)
                              && (not (testBit mask (2 * i + 1)) || b)
                            | (i, b) <- zip ks bs ]
      cs = mapM (const [False, True]) ks
      ratio bs = eval bs num / eval bs den
      go isMax lam =
        let f bs = eval bs num - lam * eval bs den
            v  = (if isMax then L.maximumBy else L.minimumBy) (comparing f) cs
            fv = f v
        in if (if isMax then fv <= 1e-9 else fv >= -1e-9)
             then lam
             else if eval v den == 0
               then error "polyDinkelbach: improving corner with zero evidence"
               else go isMax (ratio v)
  in case [ bs | bs <- cs, eval bs den > 0 ] of
       []       -> error "No feasible probabilities"
       (bs0 : _) -> (go False (ratio bs0), go True (ratio bs0))

tests :: TestTree
tests = testGroup "Sweep"
  [ testGroup "Joint diagram matches credalVertices at every corner"
    [ testCase "dependent"    $ assertJoint K.dependent
    , testCase "independent"  $ assertJoint K.independent
    , testCase "ellsberg"     $ assertJoint E.ellsberg
    , testCase "montyHall"    $ assertJoint MH.montyHall
    , testCase "twoChild"     $ assertJoint TC.twoChild
    , testCase "simpleRobot"  $ assertJoint IMDP.simpleRobot
    , testCase "complexRobot" $ assertJoint IMDP.complexRobot
    , testCase "polytope2"    $ assertJoint P.polytope2
    , testCase "observedOr"   $ assertJoint observedOr
    ]

  , testGroup "Knightian widths"
    [ testCase "shared names widen: dependent" $
        knightWidths (compile K.dependent) @?= Map.fromList [("a1", 2)]

    , testCase "distinct names stay width 1: independent" $
        knightWidths (compile K.independent)
          @?= Map.fromList [("a1", 1), ("a2", 1)]

    , testCase "ellsberg" $
        knightWidths (compile E.ellsberg) @?= Map.fromList [("split", 1)]

    -- The outcome never depends on the host bias, so reduction removes
    -- the variable entirely.
    , testCase "montyHall: an irrelevant variable has width 0" $
        knightWidths (compile MH.montyHall) @?= Map.fromList [("host_bias", 0)]

    , testCase "twoChild" $
        knightWidths (compile TC.twoChild) @?= Map.fromList [("alien", 2)]

    -- Chained models widen with the step: a later variable is carried by
    -- one node per prefix history it still matters under.
    , testCase "simpleRobot3 widths grow along the chain" $
        knightWidths (compile IMDP.simpleRobot3)
          @?= Map.fromList [("move1", 1), ("move2", 2), ("move3", 3)]

    -- move2.b only matters from position 1, which one prefix reaches.
    , testCase "complexRobot" $
        knightWidths (compile IMDP.complexRobot)
          @?= Map.fromList
                [("move1.b", 1), ("move1.f", 1), ("move2.b", 1), ("move2.f", 3)]

    , testCase "the stick-break chain is all width 1" $
        case ellsbergN 12 of
          SomeImp p -> Map.elems (knightWidths (compile p))
                         @?= replicate 10 1

    , testGroup "measured, for the record"
        [ testCaseInfo "dependent"    (widthsOf K.dependent)
        , testCaseInfo "independent"  (widthsOf K.independent)
        , testCaseInfo "ellsberg"     (widthsOf E.ellsberg)
        , testCaseInfo "montyHall"    (widthsOf MH.montyHall)
        , testCaseInfo "twoChild"     (widthsOf TC.twoChild)
        , testCaseInfo "observedOr"   (widthsOf observedOr)
        , testCaseInfo "simpleRobot"  (widthsOf IMDP.simpleRobot)
        , testCaseInfo "simpleRobot3" (widthsOf IMDP.simpleRobot3)
        , testCaseInfo "complexRobot" (widthsOf IMDP.complexRobot)
        , testCaseInfo "polytope"     (widthsOf P.polytope)
        , testCaseInfo "polytope2"    (widthsOf P.polytope2)
        ]
    ]

  , testGroup "Exact bounds"
    [ testCase "dependent: E[score] = [0, 0] exactly" $ do
        assertBounds "enumeration" (0, 0) (intervalExpectation K.dependent depScore)
        assertBounds "sweep" (0, 0) (intervalExpectationSweep K.dependent depScore)

    -- The per-value boxes lose the correlation between Green and Blue.
    -- This pins the gap the sweep closes; if it fails, the interval
    -- approximation changed.
    , testCase "dependent: the interval approximation is loose here" $
        assertBounds "approx" (-5, 5) (intervalExpectationApprox K.dependent depScore)

    , testCase "dependent: branch and bound reports one wide variable" $ do
        let stats = sweepStats (sweepExpectation K.dependent depScore)
        statWide stats @?= ["a1"]

    , testCase "twoChild: P(both boys) = [0, 1/2]" $
        assertBounds "sweep" (0, 0.5) (intervalProbabilitySweep TC.twoChild id)

    , testCase "montyHall: P(switch wins) = [2/3, 2/3]" $
        assertBounds "sweep" (2/3, 2/3) (intervalProbabilitySweep MH.montyHall id)

    , testCase "complexRobot: min expected road-crossing score is 4.5" $ do
        assertBounds "enumeration" (4.5, 6.832)
          (intervalExpectation IMDP.complexRobot crossScore)
        assertBounds "sweep" (4.5, 6.832)
          (intervalExpectationSweep IMDP.complexRobot crossScore)

    , testCase "agrees with enumeration on the example models" $ do
        agreeSweep "simpleRobot" IMDP.simpleRobot reward
        agreeSweep "simpleRobot3" IMDP.simpleRobot3
          (\v -> case v of IMDP.P0 -> 0; IMDP.P1 -> 1; IMDP.P2 -> 2)
        agreeSweep "complexRobot" IMDP.complexRobot reward
        agreeSweep "polytope2" P.polytope2
          (\v -> case v of P.Red -> 2.0; P.Green -> -1.0; P.Blue -> 0.5)
        agreeSweep "ellsberg" E.ellsberg (\b -> if b == E.Red then 1.0 else 0.0)
        agreeSweep "observedOr" observedOr (\b -> if b then 3.0 else -1.0)

    , testCase "n-way Ellsberg, N = 2..12" $
        mapM_ (\n -> case ellsbergN n of
          SomeImp p -> do
            let score i = fromIntegral i :: Double
            assertBounds ("E, N = " ++ show n)
              (intervalExpectation p score) (intervalExpectationSweep p score)
            assertBounds ("P, N = " ++ show n)
              (intervalProbability p (== (n - 1)))
              (intervalProbabilitySweep p (== (n - 1))))
          [2 .. 12 :: Int]

    , testCase "rare-fault evidence keeps its feasible corner" $
        case rareFaultChain of
          SomeImp p -> assertBounds "sweep" (intervalProbability p (== 1))
                         (intervalProbabilitySweep p (== 1))

    , testCase "the achieving corners are credal vertices" $ do
        assertCornersAreVertices "polytope2" P.polytope2
          (\v -> case v of P.Red -> 2.0; P.Green -> -1.0; P.Blue -> 0.5)
        assertCornersAreVertices "simpleRobot" IMDP.simpleRobot reward
        assertCornersAreVertices "dependent" K.dependent depScore
        assertCornersAreVertices "twoChild" TC.twoChild (bool 0 1)
    ]

  , testGroup "Dinkelbach on the symbolic polynomials agrees"
    [ testCase "twoChild" $
        assertBounds "twoChild" (polyDinkelbach TC.twoChild (bool 0 1))
          (intervalProbabilitySweep TC.twoChild id)
    , testCase "observedOr" $
        assertBounds "observedOr"
          (polyDinkelbach observedOr (\b -> if b then 3.0 else -1.0))
          (intervalExpectationSweep observedOr (\b -> if b then 3.0 else -1.0))
    , testCase "dependent" $
        assertBounds "dependent" (polyDinkelbach K.dependent depScore)
          (intervalExpectationSweep K.dependent depScore)
    , testCase "complexRobot" $
        assertBounds "complexRobot" (polyDinkelbach IMDP.complexRobot reward)
          (intervalExpectationSweep IMDP.complexRobot reward)
    ]

  , testGroup "Empty credal set"
    [ testCase "the sweep throws like the other backends" $ do
        assertNoFeasible "intervalExpectationSweep"
          (intervalExpectationSweep infeasible (bool 0 1))
        assertNoFeasible "intervalProbabilitySweep"
          (intervalProbabilitySweep infeasible id)
    ]
  ]
