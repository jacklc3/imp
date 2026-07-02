{-# LANGUAGE QualifiedDo, RebindableSyntax #-}

module Imp.Examples.Basic where

import Imp.Prelude as Imp

-- | Fair coin flip.
fairCoin :: Imp '[] Bool
fairCoin = flip 0.5

-- | Two independent coin flips.
twoCoins :: Imp '[] (Bool, Bool)
twoCoins = Imp.do
  a <- flip 0.5
  b <- flip 0.5
  Imp.return (a, b)

-- | Biased coin.
biasedCoin :: Imp '[] Bool
biasedCoin = flip 0.7

-- | OR of two fair coins.
coinOr :: Imp '[] Bool
coinOr = Imp.do
  a <- flip 0.5
  b <- flip 0.5
  Imp.return (a || b)

-- | Three-sided "die" from two flips.
data Three = Red | Blue | Green
  deriving (Eq, Ord, Show)

threeSided :: Imp '[] Three
threeSided = Imp.do
  a <- flip 0.5
  b <- flip 0.5
  Imp.return $ case (a, b) of
    (True,  True)  -> Red
    (True,  False) -> Blue
    (False, True)  -> Green
    (False, False) -> Red
