module Imp.Semiring
  ( Semiring(..)
  , RealS(..)
  , DualS(..)
  , IntervalS(..)
  , PolyS(..)
  , dualConst
  , dualVar
  , polyConst
  , polyVar
  , polyComplement
  ) where

import Data.Bits (bit, (.|.))
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V

class Semiring a where
  zero :: a
  one  :: a
  (.+.) :: a -> a -> a
  (.*.) :: a -> a -> a

infixl 6 .+.
infixl 7 .*.

newtype RealS = RealS { getReal :: Double }
  deriving newtype (Show, Eq)

instance Semiring RealS where
  zero = RealS 0
  one  = RealS 1
  RealS a .+. RealS b = RealS (a + b)
  RealS a .*. RealS b = RealS (a * b)

-- | Dual number for forward-mode AD through WMC.
--   DualS value partials — partials is a vector of partial derivatives.
data DualS = DualS !Double !(V.Vector Double)
  deriving (Show, Eq)

instance Semiring DualS where
  zero = DualS 0 V.empty
  one  = DualS 1 V.empty
  DualS a da .+. DualS b db = DualS (a + b) (vzipPlus da db)
  -- Product rule: d(a*b) = a*db + da*b
  DualS a da .*. DualS b db =
    DualS (a * b) (vzipPlus (vscale a db) (vscale b da))

-- | Create a constant dual number (zero partials).
dualConst :: Double -> DualS
dualConst x = DualS x V.empty

-- | Create a dual number for parameter i out of n total parameters.
dualVar :: Int -> Int -> Double -> DualS
dualVar n i x = DualS x (V.generate n (\j -> if j == i then 1.0 else 0.0))

-- | Lower and upper probability bounds, carried through WMC.
--
--   At probabilistic nodes, both bounds are scaled by the (known) weight:
--   @IntervalS w w .*. IntervalS lo hi = IntervalS (w*lo) (w*hi)@.
data IntervalS = IntervalS !Double !Double
  deriving (Show, Eq)

instance Semiring IntervalS where
  zero = IntervalS 0 0
  one  = IntervalS 1 1
  IntervalS a b .+. IntervalS c d = IntervalS (a + c) (b + d)
  IntervalS a b .*. IntervalS c d = IntervalS (a * c) (b * d)

-- Helpers for variable-length partial vectors.
-- Empty vectors act as zero vectors of any size.
vzipPlus :: V.Vector Double -> V.Vector Double -> V.Vector Double
vzipPlus a b
  | V.null a  = b
  | V.null b  = a
  | otherwise = V.zipWith (+) a b

vscale :: Double -> V.Vector Double -> V.Vector Double
vscale s v
  | V.null v  = v
  | otherwise = V.map (* s) v

-- | Multilinear polynomial over the Knightian parameters, for exact
--   symbolic WMC.
--
--   Each Knightian parameter @p_i@ is identified with bit @i@; the monomial
--   @∏_{i∈S} p_i@ is the 'Integer' whose set bits are exactly @S@, and the
--   map sends each monomial to its coefficient.  'zero' is the empty map;
--   'one' is the constant @1@ (the empty monomial @∅@).
--
--   Because an ordered BDD reads each variable at most once on any path,
--   WMC over 'PolyS' stays multilinear: every '.*.' in the WMC recurrence
--   multiplies polynomials over /disjoint/ parameter sets.
--
--   INVARIANT: '.*.' assumes its operands share no parameters (which holds
--   for the WMC recurrence).  It combines two monomials by bitwise-or of
--   their masks; since @p_i * p_i = p_i@ holds only at @p_i ∈ {0,1}@ and
--   not across @[0,1]@, multiplying /overlapping/ monomials would be
--   unsound.  Inference only ever adds ('.+.') polynomials that share
--   parameters, so the invariant is preserved.
newtype PolyS = PolyS { getPoly :: Map.Map Integer Double }
  deriving (Show, Eq)

instance Semiring PolyS where
  zero = PolyS Map.empty
  one  = PolyS (Map.singleton 0 1)
  PolyS a .+. PolyS b = PolyS (prunePoly (Map.unionWith (+) a b))
  PolyS a .*. PolyS b = PolyS $ prunePoly $ Map.fromListWith (+)
    [ (ma .|. mb, ca * cb)
    | (ma, ca) <- Map.toList a
    , (mb, cb) <- Map.toList b
    ]

-- | Drop monomials whose coefficient has cancelled to exactly zero, keeping
--   the representation minimal without perturbing the value.
prunePoly :: Map.Map Integer Double -> Map.Map Integer Double
prunePoly = Map.filter (/= 0)

-- | A constant polynomial.
polyConst :: Double -> PolyS
polyConst x = PolyS (if x == 0 then Map.empty else Map.singleton 0 x)

-- | The polynomial @p_i@ for Knightian parameter @i@.
polyVar :: Int -> PolyS
polyVar i = PolyS (Map.singleton (bit i) 1)

-- | The complement @1 - p_i@ (the low-branch weight of Knightian variable @i@).
polyComplement :: Int -> PolyS
polyComplement i = PolyS (Map.fromList [(0, 1), (bit i, -1)])
