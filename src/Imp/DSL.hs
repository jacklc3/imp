{-# LANGUAGE AllowAmbiguousTypes #-}
-- | The graded monad DSL: programs graded by their Knightian choice names.
module Imp.DSL
  ( Imp(..)
  , flip
  , knight
  , interval
  , observe
  , tag
  , IfThenElse(..)
  , IfR
  , Imp.DSL.return
  , (Imp.DSL.>>=)
  , (Imp.DSL.>>)
  , Imp.DSL.fmap
  ) where

import Prelude hiding (return, (>>=), (>>), flip, fmap)
import Data.Proxy (Proxy(..))
import GHC.TypeLits (KnownSymbol, Symbol)
import Imp.DSL.Grade (Merge, Union, TagAll)

-- | A probabilistic program greaded by @g@,
-- a type-level list of Symbols tracking which Knightian names this program uses.
data Imp (g :: [Symbol]) a where
  ImpReturn  :: a -> Imp '[] a
  ImpBind    :: Imp g1 a -> (a -> Imp g2 b) -> Imp (Merge g1 g2) b
  ImpMap     :: (a -> b) -> Imp g a -> Imp g b
  ImpFlip    :: !Double -> Imp '[] Bool
  ImpKnight  :: KnownSymbol n => Proxy n -> Imp '[n] Bool
  ImpObserve :: Bool -> Imp '[] ()
  ImpTag     :: KnownSymbol t => Proxy t -> Imp g a -> Imp (TagAll t g) a
  ImpBranch  :: Bool -> Imp g1 a -> Imp g2 a -> Imp (Union g1 g2) a

-- | Graded monad return.
return :: a -> Imp '[] a
return = ImpReturn

-- | Graded monad bind.
infixl 1 >>=
(>>=) :: Imp g1 a -> (a -> Imp g2 b) -> Imp (Merge g1 g2) b
(>>=) = ImpBind

-- | Graded monad sequence.
infixl 1 >>
(>>) :: Imp g1 a -> Imp g2 b -> Imp (Merge g1 g2) b
m >> n = ImpBind m (const n)

-- | Graded functor map (explicit for efficiency).
fmap :: (a -> b) -> Imp g a -> Imp g b
fmap = ImpMap

-- | Probabilistic coin flip with probability p of True.
flip :: Double -> Imp '[] Bool
flip = ImpFlip

-- | Knightian (adversarial) binary choice, named at the type level.
--   Usage: @knight \@\"x\"@
knight :: forall n. KnownSymbol n => Imp '[n] Bool
knight = ImpKnight (Proxy @n)

-- | Interval-valued probability: @interval \@\"n\" lo hi@ returns a @Bool@
--   with @P(True) ∈ [lo, hi]@.
interval :: forall n. KnownSymbol n => Double -> Double -> Imp '[n] Bool
interval lo hi = ImpBind (ImpKnight (Proxy @n)) $ \x ->
  ImpFlip (if x then hi else lo)

-- | Condition on a Boolean predicate being True.
observe :: Bool -> Imp '[] ()
observe = ImpObserve

-- | Tag all Knightian choices in a subprogram enabling reusage.
tag :: forall t g a. KnownSymbol t => Imp g a -> Imp (TagAll t g) a
tag = ImpTag (Proxy @t)

-- ---------------------------------------------------------------------------
-- IfThenElse: grade-aware branching for RebindableSyntax
-- ---------------------------------------------------------------------------

-- | Compute the result type of an @if-then-else@ expression.
--   For @Imp@ branches with potentially different grades, the result grade is their 'Union'.
type family IfR t f where
  IfR (Imp g1 a) (Imp g2 a) = Imp (Union g1 g2) a
  IfR t          f           = t

-- | Overloaded @if-then-else@ for use with @RebindableSyntax@.
--
--   The pure instance is marked @INCOHERENT@ so that GHC can commit to
--   it when the branch types are not yet determined.
class IfThenElse t f where
  ifThenElse :: Bool -> t -> f -> IfR t f

instance {-# INCOHERENT #-} (a ~ b, IfR a b ~ a) => IfThenElse a b where
  ifThenElse True  t _ = t
  ifThenElse False _ f = f

instance IfThenElse (Imp g1 a) (Imp g2 a) where
  ifThenElse = ImpBranch
