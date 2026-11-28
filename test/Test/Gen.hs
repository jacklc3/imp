{-# LANGUAGE GADTs #-}
-- | Differential testing of every backend against enumeration on random programs.
module Test.Gen
  ( tests
  , SomeImp(..)
  , someBranch
  , ellsbergN
  ) where

import Control.Monad (replicateM)
import Control.Monad.State.Strict
import Data.Bits (shiftR, xor)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GHC.TypeLits (SomeSymbol(..), someSymbolVal)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Util (assertBounds, assertNoFeasible, enumExpectation, enumMarginal, enumProbability,
                  evalPoly)

import Imp.DSL (Imp(..))
import Imp.Inference

-- | A program with its grade hidden.
data SomeImp a where
  SomeImp :: Imp g a -> SomeImp a

-- ---------------------------------------------------------------------------
-- Deterministic generator (splitmix64)
-- ---------------------------------------------------------------------------

newtype Rng = Rng Word64

nextWord :: Rng -> (Word64, Rng)
nextWord (Rng s) =
  let s' = s + 0x9E3779B97F4A7C15
      z1 = (s' `xor` (s' `shiftR` 30)) * 0xBF58476D1CE4E5B9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
  in (z2 `xor` (z2 `shiftR` 31), Rng s')

type Gen = State Rng

runGen :: Word64 -> Gen a -> a
runGen seed g = evalState g (Rng seed)

-- | Uniform draw from @0 .. n-1@.
range :: Int -> Gen Int
range n = (\w -> fromIntegral (w `mod` fromIntegral n)) <$> state nextWord

pick :: [a] -> Gen a
pick xs = (xs !!) <$> range (length xs)

-- ---------------------------------------------------------------------------
-- Program generation
-- ---------------------------------------------------------------------------

-- | @x <- cond; if x then l else r@, under a hidden grade.
someBranch :: Imp g Bool -> SomeImp a -> SomeImp a -> SomeImp a
someBranch cond (SomeImp l) (SomeImp r) =
  SomeImp (ImpBind cond (\b -> ImpBranch b l r))

-- | Random decision tree over @Int@ outcomes: probabilistic and Knightian
--   branching, with occasional rejecting observes.
genProgram :: Int      -- ^ depth budget
           -> Int      -- ^ outcome count; leaves return @0 .. outcomes-1@
           -> [String] -- ^ Knightian names still allowed on this path
           -> Gen (SomeImp Int)
genProgram depth outcomes = go depth
  where
    leaf = SomeImp . ImpReturn <$> range outcomes
    rejectLeaf = SomeImp (ImpBind (ImpObserve False) (\_ -> ImpReturn 0))
    go 0 _ = leaf
    go d avail = do
      c <- range 10
      if c < 4
        then do
          p  <- pick [0.1, 0.25, 0.5, 0.75, 0.9]
          sl <- go (d - 1) avail
          sr <- go (d - 1) avail
          return (someBranch (ImpFlip p) sl sr)
        else if c < 7 && not (null avail)
          then do
            name <- pick avail
            let avail' = filter (/= name) avail
            sl <- go (d - 1) avail'
            sr <- go (d - 1) avail'
            return $ case someSymbolVal name of
              SomeSymbol proxy -> someBranch (ImpKnight proxy) sl sr
          else if c == 7
            then return rejectLeaf
            else leaf

-- | The n-way Ellsberg stick-break chain of @bench-ellsberg@, built at runtime.
ellsbergN :: Int -> SomeImp Int
ellsbergN n =
  someBranch (ImpFlip (1 / fromIntegral n)) (SomeImp (ImpReturn 0)) (chain 1)
  where
    chain k
      | k == n - 1 = SomeImp (ImpReturn k)
      | otherwise  = case someSymbolVal ("c" ++ show k) of
          SomeSymbol proxy ->
            someBranch (ImpKnight proxy) (SomeImp (ImpReturn k)) (chain (k + 1))

-- ---------------------------------------------------------------------------
-- The differential property
-- ---------------------------------------------------------------------------

-- | How many Knightian names and how much depth to generate.
data Profile = Profile
  { profNames :: Int  -- ^ upper bound on distinct Knightian names
  , profDepth :: Int  -- ^ minimum decision-tree depth
  }

-- | Many names, shallow: mostly width 1.
wideNames :: Profile
wideNames = Profile 6 2

-- | Few names, deep: names recur, so widths climb.
sharedNames :: Profile
sharedNames = Profile 3 3

-- | One random program and score function, all backends against enumeration.
checkSeed :: Profile -> Word64 -> Assertion
checkSeed prof seed = do
  let (prog, scores) = runGen seed $ do
        outcomes <- (2 +) <$> range 3
        names    <- (1 +) <$> range (profNames prof)
        depth    <- (profDepth prof +) <$> range 4
        p  <- genProgram depth outcomes [ "k" ++ show i | i <- [1 .. names :: Int] ]
        ss <- replicateM outcomes (subtract 10 <$> range 21)
        return (p, ss)
      score i = fromIntegral (scores !! i) :: Double
  case prog of
    SomeImp p -> case credalVertices p of
      [] -> assertNoFeasible "sweep" (intervalExpectation p score)
      _  -> do
        let oracle@(olo, ohi) = enumExpectation p score
        assertBounds "sweep" oracle (intervalExpectation p score)
        assertBounds "sweep P" (enumProbability p (== 0))
          (intervalProbability p (== 0))
        let enum = enumMarginal p
        mapM_ (\(v, b) -> assertBounds ("marginal " ++ show v) (enum Map.! v) b)
              (Map.toList (marginal p))
        let (cLo, cHi) = sweepCorners (sweepExpectation p score)
        assertCorner "lower" p score olo cLo
        assertCorner "upper" p score ohi cHi
        assertPolyCorner "lower" p score olo cLo
        assertPolyCorner "upper" p score ohi cHi
        -- Gradient iterates never leave the credal set.
        let (_, up) = optimizeExpectation p score 60 0.2
            (_, dn) = optimizeExpectation p score 60 (-0.2)
        olo - 1e-6 <= dn @? ("descent " ++ show dn ++ " below lower " ++ show olo)
        ohi + 1e-6 >= up @? ("ascent " ++ show up ++ " above upper " ++ show ohi)

-- | A reported corner must be feasible and attain the reported bound.
assertCorner :: String -> Imp g Int -> (Int -> Double) -> Double
             -> Map.Map String Bool -> Assertion
assertCorner side p score expected corner = case cornerMarginal p corner of
  Nothing -> assertFailure (side ++ " corner is infeasible")
  Just d  ->
    let got = sum [ score v * pr | (v, pr) <- Map.toList d ]
    in abs (got - expected) < 1e-6 @?
         (side ++ " corner attains " ++ show got ++ ", not " ++ show expected)

-- | The polynomials at a reported corner must attain the reported bound.
assertPolyCorner :: String -> Imp g Int -> (Int -> Double) -> Double -> Map.Map String Bool
                 -> Assertion
assertPolyCorner side p score expected corner =
  let (counts, total) = marginalPolynomials p
      at = evalPoly ((\b -> if b then 1 else 0) <$> corner)
      got = sum [ score v * at q | (v, q) <- Map.toList counts ] / at total
  in abs (got - expected) < 1e-6 @?
       (side ++ " polynomials give " ++ show got ++ ", not " ++ show expected)

tests :: TestTree
tests = testGroup "Differential"
  [ testGroup "many names, shallow"
      [ testCase ("seed " ++ show s) (checkSeed wideNames s) | s <- [1 .. 200] ]
  , testGroup "shared names, deep"
      [ testCase ("seed " ++ show s) (checkSeed sharedNames s) | s <- seeds ]
  ]
  where
    -- 2308 once reported an upper bound no corner attains.
    seeds = 2308 : [1 .. 200 :: Word64]
