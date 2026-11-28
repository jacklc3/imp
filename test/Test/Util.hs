-- | Assertion and inspection helpers shared by the test modules.
module Test.Util
  ( assertApprox
  , assertBounds
  , assertMap
  , assertDist
  , assertNoFeasible
  , evalPoly
  , enumExpectation
  , enumProbability
  , enumMarginal
  , knightNames
  , roundDist
  ) where

import Control.Exception (ErrorCall, evaluate, try)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Test.Tasty.HUnit

import Imp.DSL (Imp)
import Imp.Inference (Polynomial, credalVertices, optimizeProbability)

-- | The Knightian variable names a program allocates, as the compiler sees them.
knightNames :: Ord a => Imp g a -> [String]
knightNames prog = Map.keys (fst (optimizeProbability prog (const True) 1 0.1))

-- | Exact expectation bounds by enumerating the credal set's vertices.
enumExpectation :: Ord a => Imp g a -> (a -> Double) -> (Double, Double)
enumExpectation prog score = spread [ sum [ score v * p | (v, p) <- Map.toList d ]
                                    | d <- credalVertices prog ]

-- | Exact probability bounds by enumerating the credal set's vertices.
enumProbability :: Ord a => Imp g a -> (a -> Bool) -> (Double, Double)
enumProbability prog predicate = enumExpectation prog (\v -> if predicate v then 1 else 0)

-- | Exact per-value bounds by enumerating the credal set's vertices.
enumMarginal :: Ord a => Imp g a -> Map a (Double, Double)
enumMarginal prog = case credalVertices prog of
  []    -> error "No feasible probabilities"
  dists -> spread <$> Map.unionsWith (++) [ (: []) <$> d | d <- dists ]

-- | The min and max of a list, or the empty-credal-set error.
spread :: [Double] -> (Double, Double)
spread [] = error "No feasible probabilities"
spread xs = (minimum xs, maximum xs)

-- | A polynomial's value at an assignment of the Knightian parameters.
evalPoly :: Map String Double -> Polynomial -> Double
evalPoly ps poly =
  sum [ coeff * product [ if b then ps Map.! n else 1 - ps Map.! n | (n, b) <- Map.toList mono ]
      | (mono, coeff) <- Map.toList poly ]

-- | Round a distribution's probabilities to 3 decimal places for comparison.
roundDist :: Map a Double -> Map a Double
roundDist = fmap (\v -> fromIntegral (round (v * 1000) :: Int) / 1000)

-- | Assert that two Doubles are approximately equal (within 1e-6).
assertApprox :: String -> Double -> Double -> Assertion
assertApprox label expected actual =
  abs (actual - expected) < 1e-6 @?
    (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

-- | Assert a lower/upper bound pair.
assertBounds :: String -> (Double, Double) -> (Double, Double) -> Assertion
assertBounds label (elo, ehi) (lo, hi) = do
  assertApprox (label ++ " lower") elo lo
  assertApprox (label ++ " upper") ehi hi

-- | Assert the exact key list and pair of a bounds map.
assertMap :: (Ord k, Show k)
          => String -> [(k, (Double, Double))] -> Map k (Double, Double) -> Assertion
assertMap label expected actual = do
  Map.keys actual @?= map fst expected
  mapM_ (\(k, b) -> assertBounds (label ++ " " ++ show k) b (actual Map.! k)) expected

-- | Assert the exact key list and probability of a distribution map.
assertDist :: (Ord k, Show k) => String -> [(k, Double)] -> Map k Double -> Assertion
assertDist label expected actual = do
  Map.keys actual @?= map fst expected
  mapM_ (\(k, p) -> assertApprox (label ++ " " ++ show k) p (actual Map.! k)) expected

-- | Assert that forcing the value throws the empty-credal-set error.
assertNoFeasible :: Show a => String -> a -> Assertion
assertNoFeasible label x = do
  result <- try (evaluate (length (show x)))
  case result of
    Left e  -> "No feasible probabilities" `isPrefixOf` show (e :: ErrorCall) @?
                 (label ++ ": unexpected error: " ++ show e)
    Right _ -> assertFailure (label ++ ": expected an error, got " ++ show x)
