{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module Imp.BDD.Compile
  ( Compiled
  , compile
  , eventBDD
  ) where

import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy(..))
import GHC.TypeLits (KnownSymbol, symbolVal)

import Imp.BDD
import Imp.BDD.Builder
import Imp.BDD.WMC (Weight(..))
import Imp.DSL (Imp(..))

-- | A world: a possible return value paired with its BDD guard.
type World a = (a, BDD)

-- | Compiled program: manager, variable weights, knights by name, and
--   one indicator BDD per value.
type Compiled a = (BDDManager, IntMap Weight, Map String VarLabel, [World a])

-- | State accumulated during compilation.
data CompileState = CompileState
  { csMgr     :: !BDDManager
  , csWeights :: !(IntMap Weight)
  , csKnights :: !(Map String VarLabel)
  } deriving (Show)

-- | Read-only environment for compilation.
newtype CompileEnv = CompileEnv
  { ceTag :: String
  }

initState :: CompileState
initState = CompileState emptyManager IntMap.empty Map.empty

type CompileM = ReaderT CompileEnv (State CompileState)

-- | Compile an Imp program and combine each value's world guards into a
--   single BDD.
compile :: Ord a => Imp g a -> Compiled a
compile prog =
  let (worlds, st) = runState (runReaderT (compileM prog) (CompileEnv "")) initState
      grouped = Map.fromListWith (++) [(v, [g]) | (v, g) <- worlds]
      (merged, mgr') = runState (traverse bddAny grouped) (csMgr st)
  in (mgr', csWeights st, csKnights st, Map.toList merged)

-- | Indicator BDD of an event.  Also returns the updated manager.
eventBDD :: (a -> Bool) -> [World a] -> BDDManager -> (BDD, BDDManager)
eventBDD predicate worlds =
  runState (bddAny [g | (v, g) <- worlds, predicate v])

-- | Lift a BDD-manager action into the compile monad.
liftBDDM :: BDDM a -> CompileM a
liftBDDM bddm = do
  mgr <- lift (gets csMgr)
  let (a, mgr') = runState bddm mgr
  lift $ modify' $ \s -> s { csMgr = mgr' }
  return a

-- | Resolve a (possibly tag-prefixed) Knightian name.
resolveName :: String -> CompileM String
resolveName baseName = do
  currentTag <- asks ceTag
  return $ if null currentTag then baseName else currentTag ++ "." ++ baseName

-- | Allocate a fresh probabilistic BDD variable with the given Bernoulli weight.
flipVar :: Double -> CompileM BDD
flipVar p = do
  (var, varLabel) <- liftBDDM newVar
  lift $ modify' $ \s -> s
    { csWeights = IntMap.insert (unVarLabel varLabel) (Prob p) (csWeights s) }
  return var

-- | Return the BDD variable for a Knightian name, allocating one if it
--   hasn't been seen before.
knightVar :: forall n. KnownSymbol n => CompileM BDD
knightVar = do
  name <- resolveName (symbolVal (Proxy :: Proxy n))
  knights <- lift (gets csKnights)
  case Map.lookup name knights of
    Just varLabel -> liftBDDM (varBDD varLabel)
    Nothing -> do
      (var, varLabel) <- liftBDDM newVar
      lift $ modify' $ \s -> s
        { csWeights = IntMap.insert (unVarLabel varLabel) (Knight (Map.size (csKnights s))) (csWeights s)
        , csKnights = Map.insert name varLabel (csKnights s)
        }
      return var

-- | Compile a program to worlds.
compileM :: Imp g a -> CompileM [World a]
compileM = \case
  ImpReturn a -> return [(a, BDDTrue)]
  ImpMap f m -> do
    worlds <- compileM m
    return [(f v, g) | (v, g) <- worlds]
  ImpFlip p -> do
    v <- flipVar p
    return [(True, v), (False, bddNot v)]
  ImpKnight (_ :: Proxy n) -> do
    v <- knightVar @n
    return [(True, v), (False, bddNot v)]
  ImpObserve b ->
    return [((), if b then BDDTrue else BDDFalse)]
  ImpBind m f -> do
    mWorlds <- compileM m
    fmap concat $ mapM (\(a, g) -> do
      fWorlds <- compileM (f a)
      mapM (\(b, g') -> do
        gAnd <- liftBDDM (bddAnd g g')
        return (b, gAnd)) fWorlds) mWorlds
  ImpTag (_ :: Proxy t) inner -> do
    resolvedTag <- resolveName (symbolVal (Proxy :: Proxy t))
    local (\env -> env { ceTag = resolvedTag }) (compileM inner)
  ImpBranch True  t _ -> compileM t
  ImpBranch False _ f -> compileM f
