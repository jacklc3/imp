{-# LANGUAGE QualifiedDo, RebindableSyntax #-}

module Imp.Examples.MontyHall where

import Imp.Prelude as Imp

data Door = Door1 | Door2 | Door3
  deriving (Eq, Ord, Show)

-- | Monty Hall problem with imprecise host behavior.
--
--   The car is uniformly placed behind one of three doors.
--   The player chooses Door1. The host opens a door with a goat.
--   When the car is behind Door1, the host's choice between
--   Door2 and Door3 is Knightian (adversarial).
--
--   Returns True if switching wins.
montyHall :: Imp '["host_bias"] Bool
montyHall = Imp.do
  -- Car placement: uniform over 3 doors via 2 flips
  c1 <- flip (1/3)
  c2 <- flip 0.5
  let car = if c1 then Door1
            else if c2 then Door2
            else Door3
  -- Player picks Door1. Host opens a goat door.
  -- If car is at Door1, host chooses (Knightian) between Door2/Door3.
  hostBias <- knight @"host_bias"
  let host = case car of
               Door1 -> if hostBias then Door2 else Door3
               Door2 -> Door3
               Door3 -> Door2
  -- Switch to the remaining door
  let switchTo = case host of
                   Door2 -> Door3
                   Door3 -> Door2
                   Door1 -> error "host opened player's door"
  Imp.return (switchTo == car)
