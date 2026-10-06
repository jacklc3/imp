-- | Hash-consed ADD manager and the core diagram operations.
module Imp.Diagram.Builder
  ( ADDManager
  , nodeTable
  , ADDM
    -- Manager operations.
  , emptyManager
  , newVar
  , mkNode
    -- Diagram operations.
  , substitute
  , collapse
  , reachable
  ) where

import Control.Monad.State.Strict
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.Diagram

-- | Hash-consed node store.
data ADDManager = ADDManager
  { nextNodeId  :: !Int
    -- | The hash-consed node store, keyed by t'NodeId'.
  , nodeTable   :: !(IntMap ADDNode)
  , uniqueTable :: !(Map ADDNode NodeId)
  , nextVarId   :: !Int
  } deriving stock (Show)

-- | A manager with no nodes or variables.
emptyManager :: ADDManager
emptyManager = ADDManager 0 IntMap.empty Map.empty 0

-- | ADD-manager state monad.
type ADDM = State ADDManager

-- | Allocate a fresh diagram variable.
newVar :: ADDM VarLabel
newVar = state $ \mgr ->
  (VarLabel (nextVarId mgr), mgr { nextVarId = nextVarId mgr + 1 })

-- | Hash-consed node creation.
mkNode :: ADDNode -> ADDM ADD
mkNode node@(ADDNode _ lo hi)
  | lo == hi  = return lo
  | otherwise = do
      mgr <- get
      case Map.lookup node (uniqueTable mgr) of
        Just nid -> return (ADDRef nid)
        Nothing  -> do
          let nidInt = nextNodeId mgr
              nid    = NodeId nidInt
          put mgr { nextNodeId  = nidInt + 1
                  , nodeTable   = IntMap.insert nidInt node (nodeTable mgr)
                  , uniqueTable = Map.insert node nid (uniqueTable mgr)
                  }
          return (ADDRef nid)

-- | Replace each 'Outcome' terminal by a diagram; 'Reject' stays put.
--   Sound only when the substituted diagrams' variables sit below the
--   host's, which compilation guarantees by allocation order.
substitute :: IntMap ADD -> ADD -> ADDM ADD
substitute subs = rebuild $ \t -> case t of
  Outcome i -> subs IntMap.! i
  Reject    -> ADDTerm Reject

-- | Relabel terminals and re-reduce.  Merging terminals restores the
--   canonical diagram of the coarser function, which structure-sensitive
--   readings like interval WMC depend on.
collapse :: (Terminal -> Terminal) -> ADD -> ADDM ADD
collapse f = rebuild (ADDTerm . f)

-- | Rebuild a diagram bottom-up from a terminal replacement.
rebuild :: (Terminal -> ADD) -> ADD -> ADDM ADD
rebuild f = flip evalStateT IntMap.empty . go
  where
    go (ADDTerm t) = return (f t)
    go (ADDRef (NodeId n)) = do
      cached <- gets (IntMap.lookup n)
      case cached of
        Just result -> return result
        Nothing -> do
          ADDNode v lo hi <- lift (gets ((IntMap.! n) . nodeTable))
          lo' <- go lo
          hi' <- go hi
          result <- lift (mkNode (ADDNode v lo' hi'))
          modify' (IntMap.insert n result)
          return result

-- | The nodes reachable from a root, keyed by t'NodeId'.
reachable :: ADDManager -> ADD -> IntMap ADDNode
reachable mgr = go IntMap.empty
  where
    go acc (ADDTerm _) = acc
    go acc (ADDRef (NodeId n))
      | IntMap.member n acc = acc
      | otherwise =
          let node = nodeTable mgr IntMap.! n
          in go (go (IntMap.insert n node acc) (addLow node)) (addHigh node)
