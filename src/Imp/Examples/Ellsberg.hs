{-# LANGUAGE QualifiedDo, RebindableSyntax #-}
module Imp.Examples.Ellsberg where

import Imp

data Ball = Red | Green | Blue
  deriving (Eq, Ord, Show)

-- | Ellsberg's urn.
ellsberg :: Imp '["split"] Ball
ellsberg = Imp.do
  isRed <- flip (1/3)
  isBlack <- interval @"split" 0.0 1.0
  Imp.return $ if isRed then Red
               else (if isBlack then Green else Blue)
