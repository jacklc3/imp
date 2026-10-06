-- | Semiring-parametric weighted model counting over decision diagrams.
module Imp.Diagram.WMC
  ( Weight(..)
  , wmc
  , wmcBatch
  , wmcMarginal
  ) where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import Data.IntMap.Strict (IntMap, (!))
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntMap.Lazy as Lazy
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.Diagram
import Imp.Diagram.Builder (ADDManager, nodeTable)
import Imp.Semiring

-- | A diagram variable weight.
data Weight = Prob !Double | Knight !Int
  deriving stock (Show, Eq)

-- | Weighted model count of a diagram under a terminal interpretation.
wmc :: Semiring s => (Weight -> (s, s)) -> (Terminal -> s)
    -> ADDManager -> IntMap Weight -> ADD -> s
wmc f g mgr weights add =
  evalState (wmcM mgr (Lazy.map f weights) g add) IntMap.empty

-- | Weighted model count of a batch of roots, sharing memo across the batch.
wmcBatch :: (Semiring s, Traversable t)
         => (Weight -> (s, s)) -> (Terminal -> s)
         -> ADDManager -> IntMap Weight -> t ADD -> t s
wmcBatch f g mgr weights adds =
  evalState (traverse (wmcM mgr (Lazy.map f weights) g) adds) IntMap.empty

wmcM :: Semiring s => ADDManager -> IntMap (s, s) -> (Terminal -> s)
     -> ADD -> State (IntMap s) s
wmcM _ _ g (ADDTerm t) = return (g t)
wmcM mgr weights g (ADDRef (NodeId n)) = do
  cached <- gets (IntMap.lookup n)
  case cached of
    Just val -> return val
    Nothing -> do
      let ADDNode v lo hi = nodeTable mgr ! n
          (wLo, wHi) = weights ! unVarLabel v
      loVal <- wmcM mgr weights g lo
      hiVal <- wmcM mgr weights g hi
      let !result = (wLo .*. loVal) .+. (wHi .*. hiVal)
      modify' (IntMap.insert n result)
      return result

-- | Weighted model count per outcome, in one pass.
wmcMarginal :: Semiring s => (Weight -> (s, s))
            -> ADDManager -> IntMap Weight -> ADD -> Map Int s
wmcMarginal f mgr weights root =
  Map.fromList [ (i, s) | (Outcome i, s) <- Map.toList masses ]
  where
    masses   = evalState (go root) IntMap.empty
    weights' = Lazy.map f weights
    go (ADDTerm t) = return (Map.singleton t one)
    go (ADDRef (NodeId n)) = do
      cached <- gets (IntMap.lookup n)
      case cached of
        Just val -> return val
        Nothing -> do
          let ADDNode v lo hi = nodeTable mgr ! n
              (wLo, wHi) = weights' ! unVarLabel v
          loM <- go lo
          hiM <- go hi
          let !result = Map.unionWith (.+.) (fmap (wLo .*.) loM)
                                            (fmap (wHi .*.) hiM)
          modify' (IntMap.insert n result)
          return result
