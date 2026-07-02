{-# LANGUAGE QualifiedDo, RebindableSyntax #-}

module Imp.Examples.TwoChild where

import Imp.Prelude as Imp

-- | Imprecise variant of the classical two-child problem.
--
--   A family has two children: one human, one alien (adopted via some
--   interstellar exchange programme). The human is a boy with probability
--   1/2. The alien species also has two genders, but we have no demographic
--   data — its gender is Knightian.
--
--   We condition on "at least one is a boy" and ask for P(both are boys).
--
--   Classical answer (precise priors on both): 1/3.
--   Imprecise answer (alien gender Knightian): credal set [0, 1/2].
--
--   The two endpoints arise from the two Knightian valuations:
--     * alien = boy:  observation is automatic, so P(both) = P(human) = 1/2.
--     * alien = girl: observation forces human = boy, but alien is still
--                     a girl, so P(both) = 0.
twoChild :: Imp '["alien"] Bool
twoChild = Imp.do
  humanBoy <- flip 0.5
  alienBoy <- knight @"alien"
  observe (humanBoy || alienBoy)
  Imp.return (humanBoy && alienBoy)
