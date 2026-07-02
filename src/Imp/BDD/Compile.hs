{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module Imp.BDD.Compile
  ( World
  , CompileState(..)
  , compile
  ) where

import Control.Monad.Reader
import Control.Monad.State.Strict
import GHC.TypeLits (KnownSymbol, symbolVal)
import Data.Proxy (Proxy(..))

import Imp.BDD
import Imp.BDD.Builder
import Imp.BDD.WMC
import Imp.DSL (Imp(..))
import Imp.Semiring

-- | A world: a possible return value paired with its BDD guard.
type World a = (a, BDD)

-- | State accumulated during compilation.
data CompileState = CompileState
  { csMgr        :: !BDDManager
  , csWeights    :: !(WMCParams RealS)
  , csKnightVars :: ![(String, VarLabel)]
  , csProbVars   :: ![VarLabel]
  } deriving (Show)

-- | Read-only environment for compilation (scoped, not threaded).
newtype CompileEnv = CompileEnv
  { ceTag :: String
  }

initState :: CompileState
initState = CompileState emptyManager emptyParams [] []

-- | Compilation monad: reader for scoped environment, state for
--   monotonically-growing compilation state.
type CompileM = ReaderT CompileEnv (State CompileState)

-- | Compile an Imp program to a list of worlds (value, BDD guard).
compile :: Ord a => Imp g a -> ([World a], CompileState)
compile prog = runState (runReaderT (compileM prog) (CompileEnv "")) initState

-- | Lift a BDD-manager action into the compile monad.
liftBDDM :: BDDM a -> CompileM a
liftBDDM bddm = do
  mgr <- lift (gets csMgr)
  let (a, mgr') = runBDDM bddm mgr
  lift $ modify' $ \s -> s { csMgr = mgr' }
  return a

-- | Resolve a (possibly tag-prefixed) Knightian name.
resolveName :: String -> CompileM String
resolveName baseName = do
  currentTag <- asks ceTag
  return $ if null currentTag then baseName else currentTag ++ "." ++ baseName

-- | Allocate a fresh probabilistic BDD variable with the given Bernoulli
--   weight and return the variable's BDD.
flipVar :: Double -> CompileM BDD
flipVar p = do
  (var, varLabel) <- liftBDDM newVar
  lift $ modify' $ \s -> s
    { csWeights  = setWeight varLabel (RealS (1 - p), RealS p) (csWeights s)
    , csProbVars = varLabel : csProbVars s
    }
  return var

-- | Return the BDD variable for a Knightian name, allocating one if it
--   hasn't been seen before (looked up under the current tag prefix).
knightVar :: forall n. KnownSymbol n => CompileM BDD
knightVar = do
  name <- resolveName (symbolVal (Proxy :: Proxy n))
  knightVars <- lift (gets csKnightVars)
  case lookup name knightVars of
    Just varLabel -> liftBDDM (varBDD varLabel)
    Nothing -> do
      (var, varLabel) <- liftBDDM newVar
      lift $ modify' $ \s -> s
        { csKnightVars = (name, varLabel) : csKnightVars s }
      return var

-- | BDD conjunction inside the compile monad.
andBDD :: BDD -> BDD -> CompileM BDD
andBDD a b = liftBDDM (bddAnd a b)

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
        gAnd <- andBDD g g'
        return (b, gAnd)) fWorlds) mWorlds
  ImpTag (_ :: Proxy t) inner -> do
    resolvedTag <- resolveName (symbolVal (Proxy :: Proxy t))
    local (\env -> env { ceTag = resolvedTag }) (compileM inner)
  ImpBranch True  t _ -> compileM t
  ImpBranch False _ f -> compileM f
