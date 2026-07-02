{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module Imp.DSL
  ( Imp(..)
  , flip
  , knight
  , interval
  , observe
  , tag
  , IfThenElse(..)
  , MapName(..)
  , intervalMap
  , knightMap
  , intervalN
  , knightN
  , TagMap(..)
  , tagN
  , TagFold(..)
  , foldN
  , TagScan(..)
  , scanN
  , TagFoldM(..)
  , foldmN
  , Imp.DSL.return
  , (Imp.DSL.>>=)
  , (Imp.DSL.>>)
  , Imp.DSL.fmap
  ) where

import Prelude hiding (return, (>>=), (>>), flip, fmap)
import Data.Proxy (Proxy(..))
import GHC.TypeLits (KnownSymbol, Symbol)
import Imp.DSL.Grade (Merge, Union, TagAll, ConcatMapTag, GenNames)

-- | A probabilistic program graded by Knightian choice names.
--   @g@ is a type-level list of Symbols tracking which Knightian
--   names this program uses (the grade from Liell-Cock & Staton).
data Imp (g :: [Symbol]) a where
  ImpReturn  :: a -> Imp '[] a
  ImpBind    :: Imp g1 a -> (a -> Imp g2 b) -> Imp (Merge g1 g2) b
  ImpMap     :: (a -> b) -> Imp g a -> Imp g b
  ImpFlip    :: !Double -> Imp '[] Bool
  ImpKnight  :: KnownSymbol n => Proxy n -> Imp '[n] Bool
  ImpObserve :: Bool -> Imp '[] ()
  ImpTag     :: KnownSymbol t => Proxy t -> Imp g a -> Imp (TagAll t g) a
  ImpBranch  :: Bool -> Imp g1 a -> Imp g2 a -> Imp (Union g1 g2) a

-- | Graded monad return (grade = empty).
return :: a -> Imp '[] a
return = ImpReturn

-- | Graded monad bind (grades compose via sorted merge/disjoint union).
(>>=) :: Imp g1 a -> (a -> Imp g2 b) -> Imp (Merge g1 g2) b
(>>=) = ImpBind

-- | Graded monad sequence.
(>>) :: Imp g1 a -> Imp g2 b -> Imp (Merge g1 g2) b
m >> n = ImpBind m (const n)

-- | Graded functor map.
fmap :: (a -> b) -> Imp g a -> Imp g b
fmap = ImpMap

-- | Probabilistic coin flip with probability p of True.
--   Anonymous (no label). Grade = [] (no Knightian uncertainty).
flip :: Double -> Imp '[] Bool
flip = ImpFlip

-- | Knightian (adversarial) binary choice, named at the type level.
--   Usage: @knight \@\"x\"@
knight :: forall n. KnownSymbol n => Imp '[n] Bool
knight = ImpKnight (Proxy @n)

-- | Interval-valued probability: @interval \@\"n\" lo hi@ returns a @Bool@
--   with @P(True) ∈ [lo, hi]@.  Defined as a Knightian choice of Bernoulli
--   parameter: the adversary picks the actual probability within the interval.
--
--   @
--   interval \@\"n\" lo hi  =  do  x <- knight \@\"n\"
--                                  flip (if x then hi else lo)
--   @
interval :: forall n. KnownSymbol n => Double -> Double -> Imp '[n] Bool
interval lo hi = ImpBind (ImpKnight (Proxy @n)) $ \x ->
  ImpFlip (if x then hi else lo)

-- | Condition on a Boolean predicate being True.
observe :: Bool -> Imp '[] ()
observe = ImpObserve

-- | Tag all Knightian choices in a subprogram by prepending
--   a tag to every name.  This enables reusing the same subprogram
--   multiple times with distinct names:
--
--   @
--   robot5 = Imp.do
--     move1 <- tag \@\"move1\" robotDynamics
--     let pos1 = step P1 move1
--     move2 <- tag \@\"move2\" robotDynamics
--     Imp.return (toThree (step pos1 move2))
--   @
--
--   If @robotDynamics :: Imp '[\"d1\", \"d2\"] Move@, then
--   @tag \@\"move1\" robotDynamics :: Imp '[\"move1.d1\", \"move1.d2\"] Move@.
tag :: forall t g a. KnownSymbol t => Imp g a -> Imp (TagAll t g) a
tag = ImpTag (Proxy @t)

-- ---------------------------------------------------------------------------
-- IfThenElse: grade-aware branching for RebindableSyntax
-- ---------------------------------------------------------------------------

-- | Compute the result type of an @if-then-else@ expression.
--   For @Imp@ branches with potentially different grades, the result
--   grade is their 'Union'.  For all other types, the catch-all
--   returns the first branch's type (the class constraint enforces
--   that both branches agree).
type family IfR t f where
  IfR (Imp g1 a) (Imp g2 a) = Imp (Union g1 g2) a
  IfR t          f           = t

-- | Overloaded @if-then-else@ for use with @RebindableSyntax@.
--
--   The pure instance handles standard @if@ (both branches same type).
--   The graded instance allows branches with different grades,
--   dispatching to the 'ImpBranch' constructor whose GADT signature
--   widens to the 'Union' of the two grades.
--
--   The pure instance is marked @INCOHERENT@ so that GHC can commit to
--   it when the branch types are not yet determined (e.g. polymorphic
--   numeric literals via @fromInteger@).  When the branches are known
--   to be @Imp@ values, GHC always picks the more-specific graded
--   instance.
class IfThenElse t f where
  ifThenElse :: Bool -> t -> f -> IfR t f

-- | Pure case: both branches unify to the same type.
instance {-# INCOHERENT #-} (a ~ b, IfR a b ~ a) => IfThenElse a b where
  ifThenElse True  t _ = t
  ifThenElse False _ f = f

-- | Graded case: branches may have different grades; the result grade
--   is their 'Union'.
instance IfThenElse (Imp g1 a) (Imp g2 a) where
  ifThenElse = ImpBranch

-- ---------------------------------------------------------------------------
-- MapName: iterate a single-name computation over a name list
-- ---------------------------------------------------------------------------

-- | Graded @mapM@: traverse a type-level list of Knightian names,
--   applying a single-name computation to each.
--
--   @
--   mapName \@'[\"s1\", \"s2\", \"s3\"] (interval 0.3 0.7)
--   @
--
--   is the graded equivalent of @mapM (\\_ -> interval 0.3 0.7) names@.
--   Works with any single-name computation, not just 'interval':
--
--   @
--   mapName \@'[\"x\", \"y\"] knight   -- two independent Knightian choices
--   @
class MapName (names :: [Symbol]) where
  mapName :: (forall n. KnownSymbol n => Imp '[n] a) -> Imp names [a]

instance MapName '[] where
  mapName _ = ImpReturn []

instance (KnownSymbol n, MapName ns, Merge '[n] ns ~ (n ': ns)) => MapName (n ': ns) where
  mapName f = ImpBind (f @n) $ \x ->
    ImpMap (x :) (mapName @ns f)

-- | @knightMap \@names@: independent Knightian choices, one per name.
knightMap :: MapName names => Imp names [Bool]
knightMap = mapName knight

-- | @intervalMap \@names lo hi@: independent interval choices, one per name.
intervalMap :: MapName names => Double -> Double -> Imp names [Bool]
intervalMap lo hi = mapName (interval lo hi)

-- | @knightN \@n \@base@: numbered Knightian choices.
--   @knightN \@3 \@\"a\"@ creates knights named @\"a1\"@, @\"a2\"@, @\"a3\"@.
knightN :: forall n base.
  MapName (GenNames n base) =>
  Imp (GenNames n base) [Bool]
knightN = knightMap @(GenNames n base)

-- | @intervalN \@n \@base lo hi@: numbered interval choices.
--   @intervalN \@3 \@\"t\" 0.6 0.9@ creates intervals named
--   @\"t1\"@, @\"t2\"@, @\"t3\"@.
intervalN :: forall n base.
  MapName (GenNames n base) =>
  Double -> Double -> Imp (GenNames n base) [Bool]
intervalN lo hi = mapName @(GenNames n base) (interval lo hi)

-- ---------------------------------------------------------------------------
-- TagMap: iterate a multi-name subprogram over a tag list
-- ---------------------------------------------------------------------------

-- | Graded @mapM@ over tagged subprograms: run the same multi-name
--   computation under each tag from a type-level list.
--
--   @
--   tagMap \@'[\"move1\", \"move2\", \"move3\"] robotDynamics
--   @
--
--   If @robotDynamics :: Imp '[\"d1\", \"d2\"] Move@, the result is
--   @Imp '[\"move1.d1\", \"move1.d2\", \"move2.d1\", ..., \"move3.d2\"] [Move]@.
class TagMap (tags :: [Symbol]) (g :: [Symbol]) where
  tagMap :: Imp g a -> Imp (ConcatMapTag tags g) [a]

instance TagMap '[] g where
  tagMap _ = ImpReturn []

instance ( KnownSymbol t
         , TagMap ts g
         ) => TagMap (t ': ts) g where
  tagMap prog = ImpBind (ImpTag (Proxy @t) prog) $ \x ->
    ImpMap (x :) (tagMap @ts @g prog)

-- | @tagN \@n \@base prog@: numbered tag iteration.
--   @tagN \@3 \@\"move\" robotDynamics@ runs @robotDynamics@ three times
--   under tags @\"move1\"@, @\"move2\"@, @\"move3\"@.
tagN :: forall n base g a.
  TagMap (GenNames n base) g =>
  Imp g a -> Imp (ConcatMapTag (GenNames n base) g) [a]
tagN = tagMap @(GenNames n base)

-- ---------------------------------------------------------------------------
-- TagFold: fold with accumulator over tagged subprograms
-- ---------------------------------------------------------------------------

-- | Graded left fold over tagged subprograms. Threads an accumulator
--   through each iteration, like @foldlM@.
--
--   @
--   tagFold \@'[\"move1\", \"move2\"] robotDynamics P0 (\\pos move -> step3 pos move)
--   @
class TagFold (tags :: [Symbol]) (g :: [Symbol]) where
  tagFold :: Imp g a -> b -> (b -> a -> b) -> Imp (ConcatMapTag tags g) b

instance TagFold '[] g where
  tagFold _ acc _ = ImpReturn acc

instance ( KnownSymbol t
         , TagFold ts g
         ) => TagFold (t ': ts) g where
  tagFold prog acc f = ImpBind (ImpTag (Proxy @t) prog) $ \x ->
    tagFold @ts @g prog (f acc x) f

-- | @foldN \@n \@base prog acc f@: numbered fold over tagged subprograms.
--   @foldN \@3 \@\"move\" robotDynamics P0 step3@ threads state through
--   3 tagged invocations of @robotDynamics@.
foldN :: forall n base g a b.
  TagFold (GenNames n base) g =>
  Imp g a -> b -> (b -> a -> b) -> Imp (ConcatMapTag (GenNames n base) g) b
foldN = tagFold @(GenNames n base) @g

-- ---------------------------------------------------------------------------
-- TagScan: fold keeping all intermediate states
-- ---------------------------------------------------------------------------

-- | Graded left scan over tagged subprograms. Like 'TagFold' but
--   returns all intermediate accumulator values (not just the final one).
--   This is the @scanl@/@foldl@ duality lifted to the graded monad.
--
--   @
--   tagScan \@'[\"move1\", \"move2\", \"move3\"] robotDynamics P1 step3
--   -- returns [pos_after_move1, pos_after_move2, pos_after_move3]
--   @
class TagScan (tags :: [Symbol]) (g :: [Symbol]) where
  tagScan :: Imp g a -> b -> (b -> a -> b) -> Imp (ConcatMapTag tags g) [b]

instance TagScan '[] g where
  tagScan _ _ _ = ImpReturn []

instance ( KnownSymbol t
         , TagScan ts g
         ) => TagScan (t ': ts) g where
  tagScan prog acc f = ImpBind (ImpTag (Proxy @t) prog) $ \x ->
    let acc' = f acc x
    in ImpMap (acc' :) (tagScan @ts @g prog acc' f)

-- | @scanN \@n \@base prog acc f@: numbered scan over tagged subprograms.
--   @scanN \@5 \@\"move\" robotDynamics P1 step3@ returns the robot's
--   position after each of 5 time steps.
scanN :: forall n base g a b.
  TagScan (GenNames n base) g =>
  Imp g a -> b -> (b -> a -> b) -> Imp (ConcatMapTag (GenNames n base) g) [b]
scanN = tagScan @(GenNames n base) @g

-- ---------------------------------------------------------------------------
-- TagFoldM: monadic fold (step function can observe/flip)
-- ---------------------------------------------------------------------------

-- | Graded left fold where the step function is monadic: it may use
--   'flip' and 'observe' but cannot introduce new Knightian names
--   (grade = @'[]@).  This enables conditioning at each time step.
--
--   @
--   tagFoldM \@'[\"move1\", \"move2\"] robotDynamics P1 $ \\pos move -> Imp.do
--     let pos' = step3 pos move
--     observe (pos' /= P0)
--     Imp.return pos'
--   @
class TagFoldM (tags :: [Symbol]) (g :: [Symbol]) where
  tagFoldM :: Imp g a -> b -> (b -> a -> Imp '[] b) -> Imp (ConcatMapTag tags g) b

instance TagFoldM '[] g where
  tagFoldM _ acc _ = ImpReturn acc

instance ( KnownSymbol t
         , TagFoldM ts g
         ) => TagFoldM (t ': ts) g where
  tagFoldM prog acc f = ImpBind (ImpTag (Proxy @t) prog) $ \x ->
    ImpBind (f acc x) $ \acc' ->
      tagFoldM @ts @g prog acc' f

-- | @foldmN \@n \@base prog acc f@: numbered monadic fold.
--   Like 'foldN' but the step function can use 'flip' and 'observe'.
foldmN :: forall n base g a b.
  TagFoldM (GenNames n base) g =>
  Imp g a -> b -> (b -> a -> Imp '[] b) -> Imp (ConcatMapTag (GenNames n base) g) b
foldmN = tagFoldM @(GenNames n base) @g

infixl 1 >>=
infixl 1 >>
