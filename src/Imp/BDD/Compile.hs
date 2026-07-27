{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module Imp.BDD.Compile
  ( World
  , CompileState(..)
  , compile
  , Compiled(..)
  , compileFor
  , worldsFor
  , chunksOf
  , buildWeights
  ) where

import Control.Monad.Reader
import Control.Monad.State.Strict
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy(..))
import GHC.TypeLits (KnownSymbol, symbolVal)

import Imp.BDD
import Imp.BDD.Builder
import Imp.BDD.WMC
import Imp.DSL (Imp(..))
import Imp.Semiring

-- | A world: a possible return value paired with its BDD guard.
type World a = (a, BDD)

-- | State accumulated during compilation.
data CompileState = CompileState
  { csMgr         :: !BDDManager
  , csProbWeights :: !(WMCWeights RealS)
  , csKnightVars  :: ![(String, VarLabel)]
  } deriving (Show)

-- | Read-only environment for compilation.
newtype CompileEnv = CompileEnv
  { ceTag :: String
  }

initState :: CompileState
initState = CompileState emptyManager emptyWeights []

type CompileM = ReaderT CompileEnv (State CompileState)

-- | Compile an Imp program to a list of worlds (value, BDD).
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
    { csProbWeights = setWeight varLabel (RealS (1 - p), RealS p) (csProbWeights s) }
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
        { csKnightVars = csKnightVars s ++ [(name, varLabel)] }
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

-- ---------------------------------------------------------------------------
-- Common compilation result
-- ---------------------------------------------------------------------------

-- | Pre-compiled program with all fields needed for inference.
data Compiled a = Compiled
  { cWorlds      :: [World a]
  , cMgr         :: BDDManager
  , cProbWeights :: WMCWeights RealS
  , cKnightVars  :: [(String, VarLabel)]
  , cVals        :: [a]
  , cWorldsByVal :: Map.Map a [BDD]
  }

-- | Compile an Imp program and extract the fields needed for inference.
compileFor :: Ord a => Imp g a -> Compiled a
compileFor prog =
  let (worlds, st) = compile prog
      byVal = Map.fromListWith (++) [(v, [g]) | (v, g) <- worlds]
  in Compiled
    { cWorlds      = worlds
    , cMgr         = csMgr st
    , cProbWeights = csProbWeights st
    , cKnightVars  = csKnightVars st
    , cVals        = Map.keys byVal
    , cWorldsByVal = byVal
    }

-- | Look up the guard BDDs for a given return value (empty list if absent).
worldsFor :: Ord a => Compiled a -> a -> [BDD]
worldsFor c v = Map.findWithDefault [] v (cWorldsByVal c)

-- | Split a flat list back into chunks of the given sizes.
chunksOf :: [Int] -> [a] -> [[a]]
chunksOf []     _  = []
chunksOf (n:ns) xs = let (h, t) = splitAt n xs in h : chunksOf ns t

-- | Build a 'WMCWeights' table over any semiring from a compiled program.
--   Probabilistic variables get their Bernoulli weight pair lifted by
--   @liftProb@; the @i@-th Knightian variable (in creation order) gets
--   @knightWeight i@.
buildWeights
  :: ((RealS, RealS) -> (s, s))  -- ^ lift a probabilistic weight pair
  -> (Int -> (s, s))             -- ^ weights for the i-th Knightian variable
  -> Compiled a
  -> WMCWeights s
buildWeights liftProb knightWeight c =
  let probPart = IntMap.foldrWithKey
        (\v w acc -> setWeight (VarLabel v) (liftProb w) acc)
        emptyWeights
        (wmcWeights (cProbWeights c))
  in  foldl'
        (\acc (i, (_, vl)) -> setWeight vl (knightWeight i) acc)
        probPart
        (zip [0 ..] (cKnightVars c))
