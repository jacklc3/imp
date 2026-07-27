module Imp.BDD.WMC
  ( WMCWeights(..)
  , emptyWeights
  , setWeight
  , weightVars
  , wmc
  , wmcBatch
  , wmcM
  ) where

import Control.Monad.State.Strict (StateT, evalStateT, gets, modify', lift)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.BDD
import Imp.BDD.Builder (BDDManager, BDDM, runBDDM, lookupNode)
import Imp.Semiring

-- | Weight assignment for each variable: maps variable index to
--   a pair @(w_lo, w_hi)@ of branch weights.
newtype WMCWeights s = WMCWeights { wmcWeights :: IntMap (s, s) }
  deriving (Show)

emptyWeights :: WMCWeights s
emptyWeights = WMCWeights IntMap.empty

-- | Set the weight for a variable.
setWeight :: VarLabel -> (s, s) -> WMCWeights s -> WMCWeights s
setWeight (VarLabel v) w (WMCWeights m) =
  WMCWeights (IntMap.insert v w m)

-- | The variable labels carried by a weight assignment, in ascending
--   (= allocation) order.
weightVars :: WMCWeights s -> [VarLabel]
weightVars = map VarLabel . IntMap.keys . wmcWeights

-- | Weighted model count of a BDD.
--
--   At each node with variable v, low child l, high child h:
--   @WMC(node) = w_lo * WMC(l) + w_hi * WMC(h)@
--
--   For complemented edges, NOT(if v then hi else lo) is computed as
--   @w_lo(v) * WMC(NOT lo) + w_hi(v) * WMC(NOT hi)@.
wmc :: Semiring s => BDDManager -> WMCWeights s -> BDD -> s
wmc mgr weights bdd =
  let (val, _mgr') = runBDDM (evalStateT (wmcGo weights bdd) Map.empty) mgr
  in val

-- | Batched WMC: share the memo table across a list of BDDs.
--   Saves redundant traversal of shared sub-structure between the BDDs,
--   and avoids rebuilding the memo for each query.
wmcBatch :: Semiring s => BDDManager -> WMCWeights s -> [BDD] -> [s]
wmcBatch mgr weights bdds =
  let (vals, _mgr') = runBDDM (evalStateT (mapM (wmcGo weights) bdds) Map.empty) mgr
  in vals

-- | Monadic WMC: callers thread one 'StateT' memo across many 'wmcM'
--   calls (e.g. via 'lift' alongside conditioning) so work is shared
--   across the conditioned BDDs produced by many Knightian valuations —
--   they share sub-structure thanks to hash-consing.
wmcM :: Semiring s => WMCWeights s -> BDD -> StateT (Map BDD s) BDDM s
wmcM = wmcGo

-- | Memoised WMC traversal. The memo table lives in a local StateT layer.
wmcGo :: Semiring s
      => WMCWeights s -> BDD -> StateT (Map BDD s) BDDM s
wmcGo _ BDDTrue  = return one
wmcGo _ BDDFalse = return zero
wmcGo weights bdd = do
  cached <- gets (Map.lookup bdd)
  case cached of
    Just val -> return val
    Nothing -> do
      mnode <- lift (lookupNode bdd)
      !result <- case mnode of
        Nothing -> return one
        Just node -> do
          let v = unVarLabel (bddVar node)
              (wLo, wHi) = case IntMap.lookup v (wmcWeights weights) of
                    Just wt -> wt
                    Nothing -> error $ "WMC: no weight for BDD variable " ++ show v
          loVal <- wmcGo weights (bddLow node)
          hiVal <- wmcGo weights (bddHigh node)
          let !r = (wLo .*. loVal) .+. (wHi .*. hiVal)
          return r
      modify' (Map.insert bdd result)
      return result
