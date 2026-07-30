module Test.Util (assertApprox, lookupOr0, roundDist) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Test.Tasty.HUnit

-- | Look up a value's probability in a distribution, returning 0 if absent.
lookupOr0 :: Ord a => a -> Map a Double -> Double
lookupOr0 = Map.findWithDefault 0

-- | Round a distribution's probabilities to 3 decimal places for comparison.
roundDist :: Map a Double -> Map a Double
roundDist = fmap (\v -> fromIntegral (round (v * 1000) :: Int) / 1000)

-- | Assert that two Doubles are approximately equal (within 1e-6).
assertApprox :: String -> Double -> Double -> Assertion
assertApprox label expected actual =
  abs (actual - expected) < 1e-6 @?
    (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
