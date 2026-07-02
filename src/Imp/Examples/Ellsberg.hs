{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RebindableSyntax #-}
module Imp.Examples.Ellsberg where

import Imp.Prelude as Imp

data Ball = Red | Black | Yellow
  deriving (Eq, Ord, Show)

-- | Ellsberg's paradox (1961).
--
--   An urn contains 90 balls:
--     • 30 are Red  (known)
--     • 60 are Black or Yellow, in unknown proportion
--
--   We draw one ball.
--
--   P(Red)    = 1/3         (known precisely)
--   P(Black)  ∈ [0, 2/3]   (unknown split)
--   P(Yellow) ∈ [0, 2/3]   (unknown split)
--   P(Black) + P(Yellow) = 2/3  (known precisely)
--
--   Credal set: line segment from (1/3, 2/3, 0) to (1/3, 0, 2/3).
--
--   Gamble analysis (using intervalExpectation with payoff 1 for win):
--     Gamble I   (bet on Red):           E[win] = [1/3, 1/3]  (precise)
--     Gamble II  (bet on Black):         E[win] = [0,   2/3]  (maximally imprecise)
--     Gamble III (bet on Red∨Yellow):    E[win] = [1/3, 1]    (imprecise)
--     Gamble IV  (bet on Black∨Yellow):  E[win] = [2/3, 2/3]  (precise)
--
--   Ellsberg's finding: people prefer I over II and IV over III.
--   This is inconsistent with any single prior, but consistent
--   with the credal set model — people prefer known probabilities
--   (ambiguity aversion).
ellsberg :: Imp '["split"] Ball
ellsberg = Imp.do
  isRed <- flip (1/3)
  isBlack <- interval @"split" 0.0 1.0
  Imp.return $ if isRed then Red
               else (if isBlack then Black else Yellow)
