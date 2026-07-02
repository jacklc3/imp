module Imp.BDD.WMC
  ( WMCParams(..)
  , emptyParams
  , setWeight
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
import Imp.BDD.Builder (BDDManager, BDDM, runBDDM, lookupNode, bddNot)
import Imp.Semiring

-- | Weight assignment for each variable: maps variable index to
--   a pair @(w_lo, w_hi)@ of branch weights.
newtype WMCParams s = WMCParams { wmcWeights :: IntMap (s, s) }
  deriving (Show)

emptyParams :: WMCParams s
emptyParams = WMCParams IntMap.empty

-- | Set the weight for a variable.
setWeight :: VarLabel -> (s, s) -> WMCParams s -> WMCParams s
setWeight (VarLabel v) w (WMCParams m) =
  WMCParams (IntMap.insert v w m)

-- | Weighted model count of a BDD.
--
--   At each node with variable v, low child l, high child h:
--   @WMC(node) = w_lo * WMC(l) + w_hi * WMC(h)@
--
--   For complemented edges, NOT(if v then hi else lo) is computed as
--   @w_lo(v) * WMC(NOT lo) + w_hi(v) * WMC(NOT hi)@.
wmc :: Semiring s => BDDManager -> WMCParams s -> BDD -> s
wmc mgr params bdd =
  let (val, _mgr') = runBDDM (evalStateT (wmcGo params bdd) Map.empty) mgr
  in val

-- | Batched WMC: share the memo table across a list of BDDs.
--   Saves redundant traversal of shared sub-structure between the BDDs,
--   and avoids rebuilding the memo for each query.
wmcBatch :: Semiring s => BDDManager -> WMCParams s -> [BDD] -> [s]
wmcBatch mgr params bdds =
  let (vals, _mgr') = runBDDM (evalStateT (mapM (wmcGo params) bdds) Map.empty) mgr
  in vals

-- | Monadic WMC: callers thread one 'StateT' memo across many 'wmcM'
--   calls (e.g. via 'lift' alongside conditioning) so work is shared
--   across the conditioned BDDs produced by many Knightian valuations —
--   they share sub-structure thanks to hash-consing.
wmcM :: Semiring s => WMCParams s -> BDD -> StateT (Map BDD s) BDDM s
wmcM = wmcGo

-- | Memoised WMC traversal. The memo table lives in a local StateT layer.
wmcGo :: Semiring s
      => WMCParams s -> BDD -> StateT (Map BDD s) BDDM s
wmcGo _ BDDTrue  = return one
wmcGo _ BDDFalse = return zero
wmcGo params bdd = do
  cached <- gets (Map.lookup bdd)
  case cached of
    Just val -> return val
    Nothing -> do
      mnode <- lift (lookupNode bdd)
      !result <- case mnode of
        Nothing -> return one
        Just (isComp, node) -> do
          let v = varLabelId (bddVar node)
              (wLo, wHi) = case IntMap.lookup v (wmcWeights params) of
                    Just wt -> wt
                    Nothing -> error $ "WMC: no weight for BDD variable " ++ show v
              lo = if isComp then bddNot (bddLow node) else bddLow node
              hi = if isComp then bddNot (bddHigh node) else bddHigh node
          loVal <- wmcGo params lo
          hiVal <- wmcGo params hi
          let !r = (wLo .*. loVal) .+. (wHi .*. hiVal)
          return r
      modify' (Map.insert bdd result)
      return result
