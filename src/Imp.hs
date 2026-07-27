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
--   @RebindableSyntax@ implies @NoImplicitPrelude@, so the Prelude
--   re-exported here takes over cleanly.  Driver code that only runs
--   inference should import 'Imp.Inference' directly.
module Imp
  ( module Prelude
  , module Imp.DSL
  , module Imp.DSL.Combinators
  , module Imp.Inference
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
