-- | The full inference API: re-exports every inference backend.
module Imp.Inference
  ( module Imp.Inference.Enumerate
  , module Imp.Inference.Approx
  , module Imp.Inference.Optimize
  , module Imp.Inference.Symbolic
  , module Imp.Inference.Sweep
  ) where

import Imp.Inference.Enumerate
import Imp.Inference.Approx
import Imp.Inference.Optimize
import Imp.Inference.Symbolic
import Imp.Inference.Sweep
