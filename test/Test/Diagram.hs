-- | Tests the diagram manager and WMC algorithm.
module Test.Diagram (tests) where

import Control.Monad.State.Strict (State, gets, runState)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Test.Tasty
import Test.Tasty.HUnit

import Imp.Diagram
import Imp.Diagram.Builder
import Imp.Diagram.WMC
import Imp.Semiring

probsOf :: [(VarLabel, Double)] -> IntMap Weight
probsOf probs = IntMap.fromList [ (unVarLabel vl, Prob p) | (vl, p) <- probs ]

probF :: Weight -> (ProbS, ProbS)
probF w = case w of
  Prob p   -> (ProbS (1 - p), ProbS p)
  Knight _ -> error "probF: not used in these tests"

-- | Indicator of one terminal.
is :: Terminal -> Terminal -> ProbS
is t t' = if t == t' then one else zero

-- | Run a manager action from an empty manager.
runADD :: State ADDManager a -> a
runADD m = fst (runState m emptyManager)

-- | A fresh variable choosing between two terminals.
choice :: Terminal -> Terminal -> ADDM (ADD, VarLabel)
choice lo hi = do
  vl <- newVar
  d  <- mkNode (ADDNode vl (ADDTerm lo) (ADDTerm hi))
  return (d, vl)

nodeCount :: ADDM Int
nodeCount = gets (IntMap.size . nodeTable)

tests :: TestTree
tests = testGroup "ADD"
  [ testGroup "Node creation"
    [ testCase "newVar creates distinct variables" $
        runADD (do
          v1 <- newVar
          v2 <- newVar
          return (v1 /= v2)) @? "variables should be distinct"

    , testCase "equal children collapse to the child" $
        runADD (do
          vl <- newVar
          mkNode (ADDNode vl (ADDTerm Reject) (ADDTerm Reject)))
          @?= ADDTerm Reject

    , testCase "equal nodes are interned once" $
        runADD (do
          vl <- newVar
          d1 <- mkNode (ADDNode vl (ADDTerm (Outcome 0)) (ADDTerm (Outcome 1)))
          d2 <- mkNode (ADDNode vl (ADDTerm (Outcome 0)) (ADDTerm (Outcome 1)))
          n  <- nodeCount
          return (d1 == d2, n)) @?= (True, 1)
    ]

  , testGroup "Substitute and collapse"
    [ testCase "substitute grafts a diagram over a terminal" $ do
        let ((top, inner, grafted), mgr) = runState (do
              (d1, _) <- choice (Outcome 0) (Outcome 1)
              (d2, _) <- choice (Outcome 0) (Outcome 1)
              g <- substitute (IntMap.fromList [(0, ADDTerm (Outcome 0)), (1, d2)]) d1
              return (d1, d2, g)) emptyManager
        let node r = case r of
              ADDRef (NodeId n) -> nodeTable mgr IntMap.! n
              _                 -> error "expected a node"
        addLow (node grafted) @?= ADDTerm (Outcome 0)
        addHigh (node grafted) @?= inner
        top /= grafted @? "grafting must build a new root"

    , testCase "substitute leaves Reject in place" $
        runADD (substitute IntMap.empty (ADDTerm Reject)) @?= ADDTerm Reject

    , testCase "a substitution making both children equal reduces" $
        runADD (do
          (d, _) <- choice (Outcome 0) (Outcome 1)
          substitute (IntMap.fromList [ (0, ADDTerm (Outcome 7))
                                      , (1, ADDTerm (Outcome 7)) ]) d)
          @?= ADDTerm (Outcome 7)

    , testCase "collapse merges terminals and re-reduces" $
        runADD (do
          (d, _) <- choice (Outcome 0) (Outcome 1)
          collapse (const (Outcome 0)) d) @?= ADDTerm (Outcome 0)

    , testCase "a collapse separating terminals preserves the node" $
        runADD (do
          (d, _) <- choice (Outcome 0) (Outcome 1)
          d' <- collapse id d
          return (d == d')) @? "identity collapse is identity"
    ]

  , testGroup "Reachability"
    [ testCase "reachable reports only the root's nodes" $ do
        let ((d1, _), mgr) = runState (do
              r1 <- choice (Outcome 0) (Outcome 1)
              r2 <- choice (Outcome 1) (Outcome 2)
              return (r1, r2)) emptyManager
        IntMap.size (reachable mgr (fst d1)) @?= 1
        IntMap.size (nodeTable mgr) @?= 2

    , testCase "terminals reach nothing" $
        IntMap.size (reachable emptyManager (ADDTerm Reject)) @?= 0
    ]

  , testGroup "WMC"
    [ testCase "terminals take their interpretation" $ do
        unProb (wmc probF (is (Outcome 3)) emptyManager IntMap.empty
                  (ADDTerm (Outcome 3))) @?= 1.0
        unProb (wmc probF (is (Outcome 3)) emptyManager IntMap.empty
                  (ADDTerm Reject)) @?= 0.0

    , testCase "single variable" $ do
        let ((d, vl), mgr) = runState (choice Reject (Outcome 0)) emptyManager
        unProb (wmc probF (is (Outcome 0)) mgr (probsOf [(vl, 0.7)]) d) @?= 0.7

    , testCase "two stacked variables multiply" $ do
        let ((d, l1, l2), mgr) = runState (do
              (inner, lb) <- choice Reject (Outcome 0)
              la <- newVar
              outer <- mkNode (ADDNode la (ADDTerm Reject) inner)
              return (outer, la, lb)) emptyManager
        unProb (wmc probF (is (Outcome 0)) mgr (probsOf [(l1, 0.5), (l2, 0.5)]) d)
          @?= 0.25

    , testCase "wmcBatch shares memo across roots" $ do
        let ((roots, l1, l2), mgr) = runState (do
              (inner, lb) <- choice Reject (Outcome 0)
              la <- newVar
              outer <- mkNode (ADDNode la (ADDTerm Reject) inner)
              return ([inner, outer], la, lb)) emptyManager
        map unProb (wmcBatch probF (is (Outcome 0)) mgr
                      (probsOf [(l1, 0.5), (l2, 0.25)]) roots)
          @?= [0.25, 0.125]

    , testCase "wmcMarginal agrees with per-outcome wmc" $ do
        let ((d, l1, l2), mgr) = runState (do
              (inner, lb) <- choice (Outcome 1) (Outcome 2)
              la <- newVar
              outer <- mkNode (ADDNode la (ADDTerm (Outcome 0)) inner)
              return (outer, la, lb)) emptyManager
            weights = probsOf [(l1, 0.5), (l2, 0.25)]
        Map.map unProb (wmcMarginal probF mgr weights d)
          @?= Map.fromList [ (i, unProb (wmc probF (is (Outcome i)) mgr weights d))
                           | i <- [0, 1, 2] ]
    ]
  ]
