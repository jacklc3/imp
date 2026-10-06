{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
-- | Compilation from 'Imp' programs to a single decision diagram.
--
--   Every return value becomes an 'Outcome' terminal and paths that violate
--   the evidence end in 'Reject', so a Knightian variable is decided at most
--   once per path, which is what a joint min/max over the credal set needs.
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
import GHC.TypeLits (KnownSymbol, symbolVal)

import Imp.Diagram
import Imp.Diagram.Builder
import Imp.Diagram.WMC (Weight(..))
import Imp.DSL (Imp(..))

-- | Compiled result: manager, root, variable weights, Knightian variables
--   by name, and the outcome table the 'Outcome' terminals index.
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

-- | Compile a program to its diagram and outcome table.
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

-- | How many diagram nodes test each Knightian variable.  Width 1 means the
--   diagram decides that parameter exactly once, the certificate under which
--   the local sweep in "Imp.Inference.Sweep" is exact.
knightWidths :: Compiled a -> Map String Int
knightWidths c = (\vl -> Map.findWithDefault 0 vl counts) <$> cKnights c
  where
    counts = IntMap.foldl'
      (\acc node -> Map.insertWith (+) (addVar node) (1 :: Int) acc)
      Map.empty (reachable (cManager c) (cRoot c))

-- | Lift a manager action into the compile monad.
liftADDM :: ADDM a -> CompileM a
liftADDM = lift . lift

-- | Resolve a (possibly tag-prefixed) Knightian name.
resolveName :: String -> CompileM String
resolveName baseName = do
  currentTag <- asks ceTag
  return $ if null currentTag then baseName else currentTag ++ "." ++ baseName

-- | Allocate a fresh probabilistic variable with the given Bernoulli weight.
flipVar :: Double -> CompileM VarLabel
flipVar p = do
  varLabel <- liftADDM newVar
  modify' $ \s -> s
    { csWeights = IntMap.insert (unVarLabel varLabel) (Prob p) (csWeights s) }
  return varLabel

-- | Return the variable for a Knightian name, allocating one if it hasn't
--   been seen before.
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

-- | Compile a program to a diagram and the table its terminals index.
--   An @observe False@ keeps its @()@ entry so downstream return values
--   still appear in the table, matching the outcome sets inference reports.
compileM :: Ord a => Imp g a -> CompileM (ADD, Map Int a)
compileM = \case
  ImpReturn a -> return (ADDTerm (Outcome 0), Map.singleton 0 a)
  ImpFlip p -> boolChoice =<< flipVar p
  ImpKnight (_ :: Proxy n) -> boolChoice =<< knightVar @n
  ImpObserve b ->
    return (if b then ADDTerm (Outcome 0) else ADDTerm Reject, Map.singleton 0 ())
  ImpBind m f -> do
    (dm, tm) <- compileM m
    -- One compilation of the continuation per distinct value of m; the
    -- results are grafted over m's terminals, re-indexed into a shared
    -- outcome table first so equal values share terminals.
    subs <- traverse (compileM . f) tm
    let index = Map.fromList
          (zip (Map.keys (Map.fromList [ (b, ()) | (_, tb) <- Map.elems subs
                                                 , b <- Map.elems tb ])) [0 ..])
        reindex tb = IntMap.fromList
          [ (i, ADDTerm (Outcome (index Map.! b))) | (i, b) <- Map.toList tb ]
    grafts <- traverse (\(db, tb) -> liftADDM (substitute (reindex tb) db)) subs
    root <- liftADDM (substitute (IntMap.fromList (Map.toList grafts)) dm)
    return (root, Map.fromList [ (i, b) | (b, i) <- Map.toList index ])
  ImpTag (_ :: Proxy t) inner -> do
    let baseTag = symbolVal (Proxy :: Proxy t)
    resolvedTag <- if null baseTag then asks ceTag else resolveName baseTag
    local (\env -> env { ceTag = resolvedTag }) (compileM inner)
  ImpBranch True  t _ -> compileM t
  ImpBranch False _ f -> compileM f
