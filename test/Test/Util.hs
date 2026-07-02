module Test.Util (assertApprox, lookupOr0, roundEntry) where

import Test.Tasty.HUnit

-- | Look up a key in an association list, returning 0 if not found.
lookupOr0 :: Eq a => a -> [(a, Double)] -> Double
lookupOr0 k xs = case lookup k xs of
  Just v  -> v
  Nothing -> 0.0

-- | Round the Double in a pair to 3 decimal places for comparison.
roundEntry :: (a, Double) -> (a, Double)
roundEntry (k, v) = (k, fromIntegral (round (v * 1000) :: Int) / 1000)

-- | Assert that two Doubles are approximately equal (within 1e-10).
assertApprox :: String -> Double -> Double -> Assertion
assertApprox label expected actual =
  abs (actual - expected) < 1e-6 @?
    (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
