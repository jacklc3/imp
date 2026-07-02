{-# OPTIONS_GHC -fno-full-laziness #-}
{-# LANGUAGE GADTs #-}

-- | Shared benchmark pipeline: per-case runner + CSV stdout emission.
--   Each bench main provides a list of 'BenchCase' and a 'BenchConfig',
--   then calls 'runAll'.

module Bench
  ( BenchCase(..)
  , BenchConfig(..)
  , defaultConfig
  , runAll
  ) where

import Control.Monad (replicateM, when)
import Data.List (sort)
import Data.Time.Clock (getCurrentTime, diffUTCTime)
import System.IO (hFlush, stdout)
import System.Mem (performGC)

import Imp.DSL (Imp)
import Imp.Inference
  ( intervalProbability
  , intervalProbabilityApprox
  , credalOptimizeProbability
  )

-- | A single benchmark case: an Imp program labelled by an integer N
--   (number of Knightian choices / steps, used for x-axis labelling
--   and for skipping the exact method past a threshold) plus a predicate.
data BenchCase where
  BenchCase :: Ord a => Int -> Imp g a -> (a -> Bool) -> BenchCase

-- | Median timing across the three inference methods, in seconds.
--   'brExact' is @NaN@ when exact enumeration was skipped (see 'bcMaxExactN').
data BenchResult = BenchResult
  { brN      :: Int
  , brExact  :: Double
  , brApprox :: Double
  , brGrad   :: Double
  }

data BenchConfig = BenchConfig
  { bcReps       :: Int        -- ^ median over this many reps
  , bcGradSteps  :: Int        -- ^ gradient-descent step count
  , bcGradLR     :: Double     -- ^ gradient-descent learning rate
  , bcMaxExactN  :: Maybe Int  -- ^ skip exact enumeration when @N > this@
  , bcGradBounds :: Bool       -- ^ True: run gradient in both directions for (min, max)
  , bcGcBetween  :: Bool       -- ^ True: 'performGC' before each timed rep
  }

-- | Defaults tuned for the Ellsberg-style benches (fast individual reps,
--   high-dimensional gradient landscapes).  Slower benches (e.g. Robot)
--   override 'bcGradSteps', 'bcGradLR', and 'bcGradBounds' to suit.
defaultConfig :: BenchConfig
defaultConfig = BenchConfig
  { bcReps       = 10
  , bcGradSteps  = 30
  , bcGradLR     = 0.3
  , bcMaxExactN  = Just 20
  , bcGradBounds = True
  , bcGcBetween  = True
  }

-- ---------------------------------------------------------------------------
-- Pipeline
-- ---------------------------------------------------------------------------

-- | Run every case, emitting CSV (header + per-case rows) to stdout in
--   real-time.  This is the entry point each bench main should call.
runAll :: BenchConfig -> [BenchCase] -> IO ()
runAll cfg cs = do
  putStrLn csvHeader
  hFlush stdout
  mapM_ (\c -> runBench cfg c >>= emitCsvRow) cs

-- | Run a single benchmark case, timing each of the three inference
--   methods and returning their medians.
runBench :: BenchConfig -> BenchCase -> IO BenchResult
runBench cfg (BenchCase n prog predicate) = do
  let skipExact = maybe False (n >) (bcMaxExactN cfg)
      steps     = bcGradSteps cfg
      lr        = bcGradLR cfg
  tExact  <- if skipExact
               then return (0/0)
               else timeFresh cfg (\() -> intervalProbability prog predicate)
  tApprox <- timeFresh cfg (\() -> intervalProbabilityApprox prog predicate)
  tGrad   <- timeFresh cfg $ \() ->
    if bcGradBounds cfg
      then gradientBounds steps lr prog predicate
      else let (_, v) = credalOptimizeProbability steps lr prog predicate
           in (v, v)
  return (BenchResult n tExact tApprox tGrad)

-- | Gradient-descent bounds: run credal optimization in both directions,
--   returning @(lower, upper)@.
gradientBounds :: Ord a => Int -> Double -> Imp g a -> (a -> Bool) -> (Double, Double)
gradientBounds nSteps lr prog predicate =
  let (_, pMax) = credalOptimizeProbability nSteps   lr  prog predicate
      (_, pMin) = credalOptimizeProbability nSteps (-lr) prog predicate
  in (pMin, pMax)

-- ---------------------------------------------------------------------------
-- Timing
-- ---------------------------------------------------------------------------

-- | Median wall-clock time (in seconds) of @bcReps@ fresh evaluations of
--   the supplied nullary function.  The nullary-function shape +
--   @-fno-full-laziness@ at the module level prevents GHC from hoisting
--   the pure expression into a shared CAF.
timeFresh :: BenchConfig -> (() -> (Double, Double)) -> IO Double
timeFresh cfg compute = do
  ts <- replicateM (bcReps cfg) $ do
    when (bcGcBetween cfg) performGC
    (_, t) <- timeIt $
      let (a, b) = compute () in a `seq` b `seq` return (a, b)
    return t
  return (median ts)

timeIt :: IO a -> IO (a, Double)
timeIt act = do
  t0 <- getCurrentTime
  x  <- act
  t1 <- getCurrentTime
  return (x, realToFrac (diffUTCTime t1 t0))

median :: [Double] -> Double
median xs =
  let s = sort xs
      m = length s
  in if odd m
       then s !! (m `div` 2)
       else 0.5 * (s !! (m `div` 2 - 1) + s !! (m `div` 2))

-- ---------------------------------------------------------------------------
-- CSV output
-- ---------------------------------------------------------------------------

-- | CSV column header: @N,method,time_s@.
csvHeader :: String
csvHeader = "N,method,time_s"

-- | Three CSV rows (one per method) for a single result.
emitCsvRow :: BenchResult -> IO ()
emitCsvRow r = do
  let n = brN r
  putStrLn (show n ++ ",exact,"    ++ showD (brExact  r))
  putStrLn (show n ++ ",interval," ++ showD (brApprox r))
  putStrLn (show n ++ ",gradient," ++ showD (brGrad   r))
  hFlush stdout
  where
    showD x = if isNaN x then "NaN" else show x
