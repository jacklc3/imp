{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
-- | Compilation from 'Imp' programs to ADDs.
module Imp.Diagram.Compile
  ( Compiled(..)
  , compile
  , knightWidths
  ) where

import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy(..))
import qualified Data.Set as Set
import GHC.TypeLits (KnownSymbol, symbolVal)

import Imp.Diagram
import Imp.Diagram.Builder
import Imp.Diagram.WMC (Weight(..))
import Imp.DSL (Imp(..))

-- | Compiled result: ADD manager, root, variable weights, Knightian variables,
--   and the outcome table indexed by the 'Outcome' terminals.
data Compiled a = Compiled
  { cManager  :: ADDManager
  , cRoot     :: ADD
  , cWeights  :: IntMap Weight
  , cKnights  :: Map String VarLabel
  , cOutcomes :: Map Int a
  }

-- | State accumulated during compilation.
data CompileState = CompileState
  { csWeights :: !(IntMap Weight)
  , csKnights :: !(Map String (VarLabel, Int))
  }

-- | Read-only environment for compilation.
newtype CompileEnv = CompileEnv
  { ceTag :: String
  }

initState :: CompileState
initState = CompileState IntMap.empty Map.empty

type CompileM = ReaderT CompileEnv (StateT CompileState ADDM)

-- | Compile an Imp program to its ADD and outcome table.
compile :: Ord a => Imp g a -> Compiled a
compile prog =
  let comp = runStateT (runReaderT (compileM prog) (CompileEnv "")) initState
      (((root, outcomes), st), mgr) = runState comp emptyManager
  in Compiled { cManager  = mgr
              , cRoot     = root
              , cWeights  = csWeights st
              , cKnights  = fst <$> csKnights st
              , cOutcomes = outcomes
              }

-- | The number of reachable nodes testing each Knightian variable.
knightWidths :: Compiled a -> Map String Int
knightWidths c = (\vl -> Map.findWithDefault 0 vl counts) <$> cKnights c
  where
    counts = IntMap.foldl' (\acc node -> Map.insertWith (+) (addVar node) 1 acc)
                           Map.empty (reachable (cManager c) (cRoot c))

-- | Lift an ADD-manager action into the compile monad.
liftADDM :: ADDM a -> CompileM a
liftADDM = lift . lift

-- | Resolve a (possibly tag-prefixed) Knightian name.
resolveName :: String -> CompileM String
resolveName baseName = do
  currentTag <- asks ceTag
  return $ if null currentTag then baseName else currentTag ++ "." ++ baseName

-- | Allocate a fresh probabilistic ADD variable with the given Bernoulli weight.
flipVar :: Double -> CompileM VarLabel
flipVar p = do
  varLabel <- liftADDM newVar
  modify' $ \s -> s
    { csWeights = IntMap.insert (unVarLabel varLabel) (Prob p) (csWeights s) }
  return varLabel

-- | Return the ADD variable for a Knightian name, allocating one if it
--   hasn't been seen before.
knightVar :: forall n. KnownSymbol n => CompileM VarLabel
knightVar = do
  name <- resolveName (symbolVal (Proxy :: Proxy n))
  knights <- gets csKnights
  case Map.lookup name knights of
    Just (varLabel, _) -> return varLabel
    Nothing -> do
      varLabel <- liftADDM newVar
      let i = Map.size knights
      modify' $ \s -> s
        { csWeights = IntMap.insert (unVarLabel varLabel) (Knight i) (csWeights s)
        , csKnights = Map.insert name (varLabel, i) (csKnights s)
        }
      return varLabel

-- | A Boolean choice on a variable: low edge False, high edge True.
boolChoice :: VarLabel -> CompileM (ADD, Map Int Bool)
boolChoice varLabel = do
  d <- liftADDM (mkNode (ADDNode varLabel (ADDTerm (Outcome 0)) (ADDTerm (Outcome 1))))
  return (d, Map.fromList [(0, False), (1, True)])

-- | Compile a program to an ADD and its outcome table.
compileM :: Ord a => Imp g a -> CompileM (ADD, Map Int a)
compileM = \case
  ImpReturn a -> return (ADDTerm (Outcome 0), Map.singleton 0 a)
  ImpFlip p -> boolChoice =<< flipVar p
  ImpKnight (_ :: Proxy n) -> boolChoice =<< knightVar @n
  ImpObserve b ->
    return (if b then ADDTerm (Outcome 0) else ADDTerm Reject, Map.singleton 0 ())
  ImpBind m f -> do
    (dm, tm) <- compileM m
    subs <- traverse (compileM . f) tm
    let values = Set.toAscList
          (Set.fromList [ b | (_, tb) <- Map.elems subs, b <- Map.elems tb ])
        index  = Map.fromList (zip values [0 ..])
        reindex tb = IntMap.fromList
          [ (i, ADDTerm (Outcome (index Map.! b))) | (i, b) <- Map.toList tb ]
    grafts <- traverse (\(db, tb) -> liftADDM (substitute (reindex tb) db)) subs
    root <- liftADDM (substitute (IntMap.fromList (Map.toList grafts)) dm)
    return (root, Map.fromList (zip [0 ..] values))
  ImpTag (_ :: Proxy t) inner -> do
    let baseTag = symbolVal (Proxy :: Proxy t)
    resolvedTag <- if null baseTag then asks ceTag else resolveName baseTag
    local (\env -> env { ceTag = resolvedTag }) (compileM inner)
  ImpBranch True  t _ -> compileM t
  ImpBranch False _ f -> compileM f
