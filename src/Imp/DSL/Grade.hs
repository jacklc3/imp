{-# LANGUAGE UndecidableInstances #-}
module Imp.DSL.Grade
  ( Merge
  , Union
  , TagAll
  , NatToSymbol
  , MakeName
  , GenNames
  , ConcatMapTag
  ) where

import GHC.TypeLits
  ( Natural, Symbol, AppendSymbol, ConsSymbol, NatToChar
  , CmpSymbol
  , TypeError, ErrorMessage(..), Div, Mod, type (+), type (-) )

-- | Sorted merge of two sorted @[Symbol]@ lists.
--   This is the grade monoid operation: the disjoint union in canonical
--   (lexicographic) order.  Both inputs must already be sorted; the
--   result is the sorted union.  The @\'EQ@ case produces a type error,
--   enforcing disjointness: no name may appear in both operands.
type family Merge (xs :: [Symbol]) (ys :: [Symbol]) :: [Symbol] where
  Merge '[]       ys        = ys
  Merge xs        '[]       = xs
  Merge (x ': xs) (y ': ys) = MergeH (CmpSymbol x y) x xs y ys

type family MergeH (o :: Ordering) (x :: Symbol) (xs :: [Symbol])
                                   (y :: Symbol) (ys :: [Symbol]) :: [Symbol] where
  MergeH 'LT x xs y ys = x ': Merge xs (y ': ys)
  MergeH 'EQ x _  _ _  = TypeError ('Text "Duplicate Knightian name: " ':<>: 'ShowType x)
  MergeH 'GT x xs y ys = y ': Merge (x ': xs) ys

-- | Sorted union of two sorted @[Symbol]@ lists, allowing overlap.
--   Like 'Merge' but the @\'EQ@ case /keeps/ the element instead of
--   producing a type error.  This is used for grade weakening: when
--   two branches of an @if@ use different Knightian names, their
--   grades are combined with @Union@ (the set-theoretic union) rather
--   than @Merge@ (the disjoint union).
type family Union (xs :: [Symbol]) (ys :: [Symbol]) :: [Symbol] where
  Union '[]       ys        = ys
  Union xs        '[]       = xs
  Union (x ': xs) (y ': ys) = UnionH (CmpSymbol x y) x xs y ys

type family UnionH (o :: Ordering) (x :: Symbol) (xs :: [Symbol])
                                   (y :: Symbol) (ys :: [Symbol]) :: [Symbol] where
  UnionH 'LT x xs y ys = x ': Union xs (y ': ys)
  UnionH 'EQ x xs _ ys = x ': Union xs ys
  UnionH 'GT x xs y ys = y ': Union (x ': xs) ys

-- | Tag every symbol in a list with a tag and a dot separator.
--   @TagAll \"move1\" '[\"d1\", \"d2\"] = '[\"move1.d1\", \"move1.d2\"]@
--
--   Used by 'tag' to rename all Knightian choices in a subprogram,
--   enabling the same subprogram to be reused multiple times with
--   distinct names.
type family TagAll (tag :: Symbol) (xs :: [Symbol]) :: [Symbol] where
  TagAll _ '[]       = '[]
  TagAll t (x ': xs) = AppendSymbol t (AppendSymbol "." x) ': TagAll t xs

-- ---------------------------------------------------------------------------
-- Nat-to-Symbol conversion
-- ---------------------------------------------------------------------------

-- | Convert a type-level 'Natural' to its decimal 'Symbol' representation.
--   @NatToSymbol 0 = \"0\"@, @NatToSymbol 42 = \"42\"@.
type family NatToSymbol (n :: Natural) :: Symbol where
  NatToSymbol n = NatToSymbolGo (Div n 10) (Mod n 10)

type family NatToSymbolGo (q :: Natural) (r :: Natural) :: Symbol where
  NatToSymbolGo 0 r = ConsSymbol (NatToChar (r + 48)) ""
  NatToSymbolGo q r = AppendSymbol (NatToSymbol q) (ConsSymbol (NatToChar (r + 48)) "")

-- | Build a numbered name from a base symbol and index.
--   @MakeName \"t\" 3 = \"t3\"@, @MakeName \"move\" 12 = \"move12\"@.
type MakeName (base :: Symbol) (n :: Natural) = AppendSymbol base (NatToSymbol n)

-- | Generate a list of numbered names.
--   @GenNames 3 \"t\" = '[\"t1\", \"t2\", \"t3\"]@.
--   Names are 1-indexed and in ascending order.
type family GenNames (count :: Natural) (base :: Symbol) :: [Symbol] where
  GenNames 0 _    = '[]
  GenNames n base = Merge (GenNames (n - 1) base) '[MakeName base n]

-- | Map 'TagAll' over a list of tags and concatenate the results.
--   @ConcatMapTag '[\"m1\", \"m2\"] '[\"d1\", \"d2\"]
--    = '[\"m1.d1\", \"m1.d2\", \"m2.d1\", \"m2.d2\"]@
type family ConcatMapTag (tags :: [Symbol]) (k :: [Symbol]) :: [Symbol] where
  ConcatMapTag '[]       _ = '[]
  ConcatMapTag (t ': ts) k = Merge (TagAll t k) (ConcatMapTag ts k)
