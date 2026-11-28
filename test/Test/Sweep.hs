{-# LANGUAGE GADTs #-}
{-# LANGUAGE QualifiedDo #-}
-- | Tests the sweep backend against enumeration, plus Knightian widths.
module Test.Sweep (tests) where

import Prelude hiding (return, (>>=), (>>), flip)
import Data.Bits (bit, testBit)
import Data.Bool (bool)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.List as L
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)
import GHC.TypeLits (SomeSymbol(..), someSymbolVal)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Gen (SomeImp(..), someBranch, ellsbergN)
import Test.Util (assertBounds, assertNoFeasible, enumExpectation, enumMarginal, enumProbability,
                  roundDist)

import qualified Imp.DSL as Imp
import Imp.DSL (Imp(..), flip, knight, observe)
import Imp.Diagram.Compile (Compiled(..), compile)
import Imp.Diagram.WMC (Weight(..), wmc)
import Imp.Inference
import Imp.Semiring
import Imp.Examples.Ellsberg as E
import Imp.Examples.IMDP as IMDP
import Imp.Examples.Knightian as K
import Imp.Examples.MontyHall as MH
import Imp.Examples.Polytope as P
import Imp.Examples.TwoChild as TC

-- | A score whose exact bounds on 'K.dependent' are [0, 0].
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

-- | Evidence satisfiable only via a rare fault, as @rareFault@ in Test.Inference.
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

-- | The joint ADD at every corner reproduces 'credalVertices'.
assertJoint :: (Ord a, Show a) => Imp g a -> Assertion
assertJoint prog = do
  let c = compile prog
      dists = mapMaybe (cornerMarginal prog) (allCorners (Map.keys (cKnights c)))
  L.sort (map roundDist dists) @?= L.sort (map roundDist (credalVertices prog))

-- | Sweep bounds must match enumeration.
agreeSweep :: Ord a => String -> Imp g a -> (a -> Double) -> Assertion
agreeSweep label prog score =
  assertBounds label (enumExpectation prog score)
                     (intervalExpectation prog score)

-- | Sweep per-value bounds must match enumeration.
agreeMarginal :: (Ord a, Show a) => String -> Imp g a -> Assertion
agreeMarginal label prog = do
  let enum = enumMarginal prog
      swept = marginal prog
  Map.keys swept @?= Map.keys enum
  mapM_ (\(v, (e, s)) -> assertBounds (label ++ " " ++ show v) e s)
        (Map.toList (Map.intersectionWith (,) enum swept))

-- | The corners returned by the sweep must denote real credal vertices.
assertCornersAreVertices :: (Ord a, Show a) => String -> Imp g a -> (a -> Double)
                         -> Assertion
assertCornersAreVertices label prog score = do
  let (cLo, cHi) = sweepCorners (sweepExpectation prog score)
      verts = map roundDist (credalVertices prog)
      check side corner = case cornerMarginal prog corner of
        Nothing -> assertFailure (label ++ " " ++ side ++ ": infeasible corner")
        Just d  -> roundDist d `elem` verts @?
                     (label ++ " " ++ side ++ ": corner is not a credal vertex")
  check "lower" cLo
  check "upper" cHi

-- ---------------------------------------------------------------------------
-- Width measurements, reported rather than asserted
-- ---------------------------------------------------------------------------

-- | A model's widths as @name=width@, starring those above 1.
widthsOf :: Ord a => Imp g a -> IO String
widthsOf prog =
  pure (unwords [ k ++ "=" ++ show w ++ (if w > 1 then "*" else "")
                | (k, w) <- Map.toList (knightWidths prog) ])

-- ---------------------------------------------------------------------------
-- Independent cross-check: Dinkelbach on the symbolic polynomials
-- ---------------------------------------------------------------------------

-- | Dinkelbach iteration on the N and D polynomials, independent of the sweep.
polyDinkelbach :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
polyDinkelbach prog score =
  let c = compile prog
      polyW w = case w of
        Prob p   -> (PolyS (Map.singleton 0 (1 - p)), PolyS (Map.singleton 0 p))
        Knight i -> ( PolyS (Map.singleton (bit (2 * i)) 1)
                    , PolyS (Map.singleton (bit (2 * i + 1)) 1) )
      counts = wmc polyW (cManager c) (cWeights c) (cRoot c)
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
        knightWidths K.dependent @?= Map.fromList [("a1", 2)]

    , testCase "distinct names stay width 1: independent" $
        knightWidths K.independent
          @?= Map.fromList [("a1", 1), ("a2", 1)]

    , testCase "ellsberg" $
        knightWidths E.ellsberg @?= Map.fromList [("split", 1)]

    , testCase "montyHall: an irrelevant variable has width 0" $
        knightWidths MH.montyHall @?= Map.fromList [("host_bias", 0)]

    , testCase "twoChild" $
        knightWidths TC.twoChild @?= Map.fromList [("alien", 2)]

    , testCase "simpleRobot3 widths grow along the chain" $
        knightWidths IMDP.simpleRobot3
          @?= Map.fromList [("move1", 1), ("move2", 2), ("move3", 3)]

    -- move2.b only matters from position 1, which one prefix reaches.
    , testCase "complexRobot" $
        knightWidths IMDP.complexRobot
          @?= Map.fromList
                [("move1.b", 1), ("move1.f", 1), ("move2.b", 1), ("move2.f", 3)]

    , testCase "the stick-break chain is all width 1" $
        case ellsbergN 12 of
          SomeImp p -> Map.elems (knightWidths p)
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
        assertBounds "enumeration" (0, 0) (enumExpectation K.dependent depScore)
        assertBounds "sweep" (0, 0) (intervalExpectation K.dependent depScore)

    , testCase "twoChild: P(both boys) = [0, 1/2]" $
        assertBounds "sweep" (0, 0.5) (intervalProbability TC.twoChild id)

    , testCase "montyHall: P(switch wins) = [2/3, 2/3]" $
        assertBounds "sweep" (2/3, 2/3) (intervalProbability MH.montyHall id)

    , testCase "complexRobot: min expected road-crossing score is 4.5" $ do
        assertBounds "enumeration" (4.5, 6.832)
          (enumExpectation IMDP.complexRobot crossScore)
        assertBounds "sweep" (4.5, 6.832)
          (intervalExpectation IMDP.complexRobot crossScore)

    , testCase "agrees with enumeration on the example models" $ do
        agreeSweep "simpleRobot" IMDP.simpleRobot reward
        agreeSweep "simpleRobot3" IMDP.simpleRobot3
          (\v -> case v of IMDP.P0 -> 0; IMDP.P1 -> 1; IMDP.P2 -> 2)
        agreeSweep "complexRobot" IMDP.complexRobot reward
        agreeSweep "polytope2" P.polytope2
          (\v -> case v of P.Red -> 2.0; P.Green -> -1.0; P.Blue -> 0.5)
        agreeSweep "ellsberg" E.ellsberg (\b -> if b == E.Red then 1.0 else 0.0)
        agreeSweep "observedOr" observedOr (\b -> if b then 3.0 else -1.0)

    , testCase "per-value bounds agree with enumeration" $ do
        agreeMarginal "dependent" K.dependent
        agreeMarginal "ellsberg" E.ellsberg
        agreeMarginal "montyHall" MH.montyHall
        agreeMarginal "twoChild" TC.twoChild
        agreeMarginal "complexRobot" IMDP.complexRobot
        agreeMarginal "polytope2" P.polytope2
        agreeMarginal "observedOr" observedOr

    , testCase "n-way Ellsberg, N = 2..12" $
        mapM_ (\n -> case ellsbergN n of
          SomeImp p -> do
            let score i = fromIntegral i :: Double
            assertBounds ("E, N = " ++ show n)
              (enumExpectation p score) (intervalExpectation p score)
            assertBounds ("P, N = " ++ show n)
              (enumProbability p (== (n - 1)))
              (intervalProbability p (== (n - 1))))
          [2 .. 12 :: Int]

    , testCase "rare-fault evidence keeps its feasible corner" $
        case rareFaultChain of
          SomeImp p -> assertBounds "sweep" (enumProbability p (== 1))
                         (intervalProbability p (== 1))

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
          (intervalProbability TC.twoChild id)
    , testCase "observedOr" $
        assertBounds "observedOr"
          (polyDinkelbach observedOr (\b -> if b then 3.0 else -1.0))
          (intervalExpectation observedOr (\b -> if b then 3.0 else -1.0))
    , testCase "dependent" $
        assertBounds "dependent" (polyDinkelbach K.dependent depScore)
          (intervalExpectation K.dependent depScore)
    , testCase "complexRobot" $
        assertBounds "complexRobot" (polyDinkelbach IMDP.complexRobot reward)
          (intervalExpectation IMDP.complexRobot reward)
    ]

  , testGroup "Empty credal set"
    [ testCase "the sweep throws like the other backends" $ do
        assertNoFeasible "intervalExpectation"
          (intervalExpectation infeasible (bool 0 1))
        assertNoFeasible "intervalProbability"
          (intervalProbability infeasible id)
        assertNoFeasible "marginal" (marginal infeasible)
    ]
  ]
