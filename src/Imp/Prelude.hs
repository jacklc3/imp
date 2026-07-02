-- | Custom prelude for Imp DSL programs.
--
--   Provides everything needed to write @Imp@ programs with a single import:
--
--   @
--   {-\# LANGUAGE QualifiedDo, RebindableSyntax \#-}
--   import Imp.Prelude as Imp
--   @
--
--   The @as Imp@ alias serves double duty:
--
--     * Unqualified access to Prelude functions, DSL combinators,
--       and 'ifThenElse' (needed by @RebindableSyntax@).
--     * The @Imp@ qualifier for @QualifiedDo@ desugaring
--       (@Imp.>>=@, @Imp.return@, etc.).
module Imp.Prelude
  ( module Prelude
  , module Imp.DSL
  ) where

import Prelude hiding (return, (>>=), (>>), flip, fmap)
import Imp.DSL
  ( Imp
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
  , return
  , (>>=)
  , (>>)
  , fmap
  )
