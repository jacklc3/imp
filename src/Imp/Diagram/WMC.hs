-- | Semiring-parametric weighted model counting over ADDs.
module Imp.Diagram.WMC
  ( Weight(..)
  , wmc
  ) where

import Control.Monad.State.Strict (evalState, gets, modify')
import Data.IntMap.Strict (IntMap, (!))
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntMap.Lazy as Lazy
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.Diagram
import Imp.Diagram.Builder (ADDManager, nodeTable)
import Imp.Semiring

-- | An ADD variable weight.
data Weight = Prob !Double | Knight !Int
  deriving stock (Show, Eq)

-- | Weighted model count per outcome, in one pass.
wmc :: Semiring s => (Weight -> (s, s)) -> ADDManager -> IntMap Weight -> ADD -> Map Int s
wmc f mgr weights root =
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
