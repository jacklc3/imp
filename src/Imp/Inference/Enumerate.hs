-- | Exact credal inference by enumerating Knightian valuations.
--
--   The functions returning bounds throw an error if the evidence is
--   unsatisfiable, i.e. the credal set is empty.
module Imp.Inference.Enumerate
  ( preciseMarginal
  , credalVertices
  , cornerMarginal
  , intervalProbability
  , intervalExpectation
  , marginal
  ) where

import Data.Bool (bool)
import qualified Data.List as L
import Data.Maybe (mapMaybe)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.Diagram (unVarLabel)
import Imp.Diagram.Compile (Compiled(..), compile)
import Imp.Diagram.WMC (Weight(..), wmcMarginal)
import Imp.DSL (Imp)
import Imp.Semiring (ProbS(..))

-- | Flips get Bernoulli branch pair. Knights have been conditioned away.
probWeights :: Weight -> (ProbS, ProbS)
probWeights w = case w of
  Prob p   -> (ProbS (1 - p), ProbS p)
  Knight _ -> error "probWeights: Knights should have been conditioned away"

-- | Weights at one Knightian corner: each parameter fixed to 0 or 1.
cornerWeights :: IntMap Bool -> Weight -> (ProbS, ProbS)
cornerWeights corner w = case w of
  Prob p   -> (ProbS (1 - p), ProbS p)
  Knight i -> if corner IntMap.! i then (ProbS 0, ProbS 1) else (ProbS 1, ProbS 0)

-- | Compute the min and max of a non-empty list in a single strict pass.
bounds :: Ord a => [a] -> (a, a)
bounds []     = error "No feasible probabilities"
bounds (x:xs) = L.foldl' step (x, x) xs
  where step (!mn, !mx) y = (min mn y, max mx y)

-- | The outcome distribution at a corner given by Knightian index, or
--   Nothing when the corner has zero evidence probability.
distAt :: Ord a => Compiled a -> IntMap Bool -> Maybe (Map a Double)
distAt c corner =
  let counts = wmcMarginal (cornerWeights corner) (cManager c) (cWeights c) (cRoot c)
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
      counts = wmcMarginal probWeights (cManager c) (cWeights c) (cRoot c)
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

-- | The outcome distribution at one Knightian corner by name, or Nothing
--   when the corner has zero evidence probability.  Every Knightian
--   variable must be assigned.
cornerMarginal :: Ord a => Compiled a -> Map String Bool -> Maybe (Map a Double)
cornerMarginal c corner = distAt c (IntMap.fromList (map assign (Map.toList (cKnights c))))
  where
    assign (name, vl) = case cWeights c IntMap.! unVarLabel vl of
      Knight i -> (i, Map.findWithDefault missing name corner)
      Prob _   -> error "cornerMarginal: not a Knightian variable"
      where missing = error ("cornerMarginal: no assignment for " ++ show name)

-- | Exact lower and upper probability of an event, by valuation enumeration.
intervalProbability :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
intervalProbability prog predicate =
  intervalExpectation prog (bool 0 1 . predicate)

-- | Exact lower and upper expectation of a real-valued function, by
--   valuation enumeration.
intervalExpectation :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
intervalExpectation prog score =
  bounds [ sum [score v * p | (v, p) <- Map.toList d]
         | d <- credalVertices prog ]

-- | Exact per-value marginal bounds, by valuation enumeration.
marginal :: Ord a => Imp g a -> Map a (Double, Double)
marginal prog = case credalVertices prog of
  []    -> error "No feasible probabilities"
  dists -> bounds <$> Map.unionsWith (++) [ (\x -> [x]) <$> d | d <- dists ]
