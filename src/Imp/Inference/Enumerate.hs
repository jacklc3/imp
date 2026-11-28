-- | The credal set, by enumerating Knightian valuations.
module Imp.Inference.Enumerate
  ( preciseMarginal
  , credalVertices
  , cornerMarginal
  ) where

import Data.Maybe (mapMaybe)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.Diagram (unVarLabel)
import Imp.Diagram.Compile (Compiled(..), compile)
import Imp.Diagram.WMC (Weight(..), wmc)
import Imp.DSL (Imp)
import Imp.Semiring (ProbS(..))

-- | Flips get Bernoulli branch pair. Knights have been conditioned away.
probWeights :: Weight -> (ProbS, ProbS)
probWeights w = case w of
  Prob p   -> (ProbS (1 - p), ProbS p)
  Knight _ -> error "probWeights: Knights should have been conditioned away"

-- | Flips get Bernoulli branch pair. Knights are fixed by the corner.
cornerWeights :: IntMap Bool -> Weight -> (ProbS, ProbS)
cornerWeights corner w = case w of
  Prob p   -> (ProbS (1 - p), ProbS p)
  Knight i -> if corner IntMap.! i then (ProbS 0, ProbS 1) else (ProbS 1, ProbS 0)

-- | The distribution at a corner, or Nothing if the corner is infeasible.
distAt :: Ord a => Compiled a -> IntMap Bool -> Maybe (Map a Double)
distAt c corner =
  let counts = wmc (cornerWeights corner) (cManager c) (cWeights c) (cRoot c)
      row    = Map.fromList [ (v, maybe 0 unProb (Map.lookup i counts))
                            | (i, v) <- Map.toList (cOutcomes c) ]
      !total = sum row
  in if total > 0 then Just ((/ total) <$> row) else Nothing

-- | Precise marginal distribution. Only for programs with no Knightian choices.
--   Outcomes with probability zero are omitted, unlike 'marginal', which reports
--   every return value.
preciseMarginal :: Ord a => Imp '[] a -> Map a Double
preciseMarginal prog =
  let c = compile prog
      counts = wmc probWeights (cManager c) (cWeights c) (cRoot c)
      total  = sum (unProb <$> counts)
  in if total > 0
       then Map.fromList [ (cOutcomes c Map.! i, unProb s / total)
                         | (i, s) <- Map.toList counts, unProb s > 0 ]
       else error "No feasible probabilities"

-- | Compute the vertices of the credal set, one distribution per
--   feasible Knightian valuation.  The extreme points are a subset
--   of these.
credalVertices :: Ord a => Imp g a -> [Map a Double]
credalVertices prog =
  let c = compile prog
      corners = map IntMap.fromList $
        sequence [ [(i, False), (i, True)]
                 | (_, Knight i) <- IntMap.toList (cWeights c) ]
  in mapMaybe (distAt c) corners

-- | The distribution at a corner assigning every Knightian variable by name, or
--   Nothing if the corner is infeasible.
cornerMarginal :: Ord a => Imp g a -> Map String Bool -> Maybe (Map a Double)
cornerMarginal prog = \corner ->
  distAt c (IntMap.fromList [ (i, corner Map.! name)
                            | (name, vl) <- Map.toList (cKnights c)
                            , Knight i <- [cWeights c IntMap.! unVarLabel vl] ])
  where c = compile prog
