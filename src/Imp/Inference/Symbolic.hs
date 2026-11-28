-- | Symbolic credal inference via the multilinear-polynomial semiring.
--
--   A value's conditional probability is its polynomial divided by the evidence polynomial.
module Imp.Inference.Symbolic
  ( Polynomial
  , marginalPolynomials
  ) where

import Data.Bits (bit, testBit)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Imp.Diagram (unVarLabel)
import Imp.Diagram.Compile (Compiled(..), compile)
import Imp.Diagram.WMC (Weight(..), wmc)
import Imp.DSL (Imp)
import Imp.Semiring

-- | A multilinear polynomial in the Knightian parameters, each the probability of 'True'.
--   A monomial multiplies the parameter of each name it maps to 'True', and one minus
--   the parameter of each it maps to 'False'.
type Polynomial = Map (Map String Bool) Double

-- | A constant polynomial.
polyConst :: Double -> PolyS
polyConst p = PolyS (if p == 0 then Map.empty else Map.singleton 0 p)

-- | The polynomial reading of the variable weights.
polyWeights :: Weight -> (PolyS, PolyS)
polyWeights w = case w of
  Prob p   -> (polyConst (1 - p), polyConst p)
  -- Two indicators per Knightian variable, one for @0@ and one for @1@.
  Knight i -> ( PolyS (Map.singleton (bit (2 * i))     1)
              , PolyS (Map.singleton (bit (2 * i + 1)) 1) )

-- | Each value's probability jointly with the evidence, and the evidence probability.
marginalPolynomials :: Ord a => Imp g a -> (Map a Polynomial, Polynomial)
marginalPolynomials prog =
  let c = compile prog
      names = IntMap.fromList [ (i, name) | (name, vl) <- Map.toList (cKnights c)
                                          , Knight i <- [cWeights c IntMap.! unVarLabel vl] ]
      byIndex = wmc polyWeights (cManager c) (cWeights c) (cRoot c)
      counts  = Map.fromList [ (v, named names (Map.findWithDefault zero i byIndex))
                             | (i, v) <- Map.toList (cOutcomes c) ]
  in (counts, Map.filter (/= 0) (Map.unionsWith (+) (Map.elems counts)))

-- | Name the branch indicators in each monomial.
named :: IntMap String -> PolyS -> Polynomial
named names (PolyS m) = Map.mapKeysWith (+) branches m
  where
    branches mask = Map.fromList
      [ (name, testBit mask (2 * i + 1)) | (i, name) <- IntMap.toList names
                                         , testBit mask (2 * i) || testBit mask (2 * i + 1) ]
