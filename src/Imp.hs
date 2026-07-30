-- | Single-import entry point for Imp.
--
--   @
--   {-\# LANGUAGE QualifiedDo, RebindableSyntax \#-}
--   import Imp
--   @
--
--   The single import provides both:
--
--     * Unqualified access to the Prelude, the DSL combinators, and the inference API.
--     * The @Imp.@ qualifier used by @QualifiedDo@ desugaring (@Imp.do@, @Imp.return@, @Imp.>>=@).
--
--   Driver code that only runs inference should import 'Imp.Inference' directly.
module Imp
  ( module Prelude
  , module Imp.DSL
  , module Imp.DSL.Combinators
  , module Imp.Inference
  , module Imp.Inference.Optimize
  , module Imp.Inference.Symbolic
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
  , IfR
  , return
  , (>>=)
  , (>>)
  , fmap
  )
import Imp.DSL.Combinators
  ( MapName(..)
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
  )
import Imp.Inference
import Imp.Inference.Optimize
import Imp.Inference.Symbolic
