module Imp.BDD.Builder
  ( BDDManager(..)
  , BDDM
  , runBDDM
  , emptyManager
  , newVar
  , varBDD
  , bddNot
  , bddAnd
  , bddOr
  , bddOrAll
  , bddIte
  , bddCondition
  , lookupNode
  ) where

import Control.Monad.State.Strict
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.BDD

data BDDManager = BDDManager
  { nextNodeId  :: !Int
  , nodeTable   :: !(IntMap BDDNode)
  , uniqueTable :: !(Map BDDNode NodeId)
  , iteCache    :: !(Map (BDD, BDD, BDD) BDD)
  , nextVarId   :: !Int
  } deriving (Show)

emptyManager :: BDDManager
emptyManager = BDDManager 0 IntMap.empty Map.empty Map.empty 0

newtype BDDM a = BDDM (State BDDManager a)
  deriving newtype (Functor, Applicative, Monad, MonadState BDDManager)

runBDDM :: BDDM a -> BDDManager -> (a, BDDManager)
runBDDM (BDDM m) = runState m

-- | Allocate a fresh BDD variable and return its positive literal
--   together with its 'VarLabel'.
newVar :: BDDM (BDD, VarLabel)
newVar = do
  mgr <- get
  let vl = VarLabel (nextVarId mgr)
      node = BDDNode vl BDDFalse BDDTrue
  put mgr { nextVarId = nextVarId mgr + 1 }
  bdd <- mkNode node
  return (bdd, vl)

-- | Reconstruct the BDD for a variable from its label.
--   Uses hash-consing, so returns the same BDD as the original newVar call.
varBDD :: VarLabel -> BDDM BDD
varBDD v = mkNode (BDDNode v BDDFalse BDDTrue)

-- | Negate a BDD in O(1) via complemented edges.
bddNot :: BDD -> BDD
bddNot BDDTrue     = BDDFalse
bddNot BDDFalse    = BDDTrue
bddNot (BDDRef n)  = BDDComp n
bddNot (BDDComp n) = BDDRef n

bddAnd :: BDD -> BDD -> BDDM BDD
bddAnd a b = bddIte a b BDDFalse

bddOr :: BDD -> BDD -> BDDM BDD
bddOr a b = bddIte a BDDTrue b

-- | OR together a list of BDDs using a balanced tree fold.
--   A balanced fold avoids the deep left-spine that a right-associated
--   fold would produce, which keeps intermediate BDD sizes smaller.
bddOrAll :: [BDD] -> BDDM BDD
bddOrAll []  = return BDDFalse
bddOrAll [g] = return g
bddOrAll xs  =
  let n = length xs
      (l, r) = splitAt (n `div` 2) xs
  in do
    lv <- bddOrAll l
    rv <- bddOrAll r
    bddOr lv rv

-- | If-then-else: the universal BDD operation.
bddIte :: BDD -> BDD -> BDD -> BDDM BDD
bddIte f g h
  | f == BDDTrue  = return g
  | f == BDDFalse = return h
  | g == BDDTrue && h == BDDFalse = return f
  | g == BDDFalse && h == BDDTrue = return (bddNot f)
  | g == h = return g
  | otherwise = do
      mgr <- get
      case Map.lookup (f, g, h) (iteCache mgr) of
        Just result -> return result
        Nothing -> do
          result <- bddIteInner f g h
          modify' $ \s -> s { iteCache = Map.insert (f, g, h) result (iteCache s) }
          return result

bddIteInner :: BDD -> BDD -> BDD -> BDDM BDD
bddIteInner f g h = do
  topV <- minTopVar [f, g, h]
  lo <- do
    fl <- restrict f topV False
    gl <- restrict g topV False
    hl <- restrict h topV False
    bddIte fl gl hl
  hi <- do
    fh <- restrict f topV True
    gh <- restrict g topV True
    hh <- restrict h topV True
    bddIte fh gh hh
  if lo == hi
    then return lo
    else mkNode (BDDNode topV lo hi)

-- | Get the top variable of a BDD, if it is not a constant.
getTopVar :: BDD -> BDDM (Maybe VarLabel)
getTopVar BDDTrue    = return Nothing
getTopVar BDDFalse   = return Nothing
getTopVar (BDDRef (NodeId n)) = do
  mgr <- get
  return $ bddVar <$> IntMap.lookup n (nodeTable mgr)
getTopVar (BDDComp n) = getTopVar (BDDRef n)

-- | Find the minimum (topmost) variable across non-constant BDDs.
minTopVar :: [BDD] -> BDDM VarLabel
minTopVar bdds = do
  vars <- mapM getTopVar bdds
  case [v | Just v <- vars] of
    []  -> error "minTopVar: all constants"
    vs  -> return (minimum vs)

-- | Restrict a BDD by fixing a variable to True or False.
restrict :: BDD -> VarLabel -> Bool -> BDDM BDD
restrict BDDTrue  _ _ = return BDDTrue
restrict BDDFalse _ _ = return BDDFalse
restrict bdd var val = do
  mnode <- lookupNode bdd
  case mnode of
    Nothing -> return bdd
    Just (isComp, BDDNode v lo hi)
      | v == var  -> return $ applyComp isComp (if val then hi else lo)
      | v > var   -> return bdd  -- var not in this sub-BDD
      | otherwise -> do
          lo' <- restrict (applyComp isComp lo) var val
          hi' <- restrict (applyComp isComp hi) var val
          if lo' == hi'
            then return lo'
            else mkNode (BDDNode v lo' hi')

-- | Look up a BDD reference, returning (isComplemented, node).
lookupNode :: BDD -> BDDM (Maybe (Bool, BDDNode))
lookupNode BDDTrue             = return Nothing
lookupNode BDDFalse            = return Nothing
lookupNode (BDDRef (NodeId n))  = do
  mgr <- get
  return $ (,) False <$> IntMap.lookup n (nodeTable mgr)
lookupNode (BDDComp (NodeId n)) = do
  mgr <- get
  return $ (,) True <$> IntMap.lookup n (nodeTable mgr)

applyComp :: Bool -> BDD -> BDD
applyComp False b = b
applyComp True  b = bddNot b

-- | Hash-consed node creation with complemented-edge normalization.
mkNode :: BDDNode -> BDDM BDD
mkNode node@(BDDNode _ lo hi)
  | lo == hi = return lo
  | otherwise = do
      let (node', comp) = normalize node
      mgr <- get
      case Map.lookup node' (uniqueTable mgr) of
        Just nid -> return $ if comp then BDDComp nid else BDDRef nid
        Nothing  -> do
          let nidInt = nextNodeId mgr
              nid    = NodeId nidInt
          put mgr { nextNodeId = nidInt + 1
                   , nodeTable   = IntMap.insert nidInt node' (nodeTable mgr)
                   , uniqueTable = Map.insert node' nid (uniqueTable mgr)
                   }
          return $ if comp then BDDComp nid else BDDRef nid

-- | Complemented-edge normalization: the low edge is never complemented.
normalize :: BDDNode -> (BDDNode, Bool)
normalize node@(BDDNode v lo hi) =
  case lo of
    BDDComp _ -> (BDDNode v (bddNot lo) (bddNot hi), True)
    _         -> (node, False)

-- | Condition a BDD by fixing a variable to a value.
bddCondition :: BDD -> VarLabel -> Bool -> BDDM BDD
bddCondition = restrict
