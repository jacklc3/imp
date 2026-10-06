{-# OPTIONS_GHC -fno-full-laziness #-}
{-# LANGUAGE GADTs #-}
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
import Imp.Inference (intervalProbability, intervalProbabilityApprox)
import Imp.Inference.Optimize (optimizeProbability)
import Imp.Inference.Sweep (intervalProbabilitySweep)
import Imp.Inference.Symbolic (intervalProbabilitySymbolic)

-- | A single benchmark case.
data BenchCase where
  BenchCase :: Ord a => Int -> Imp g a -> (a -> Bool) -> BenchCase

-- | Median time and the bounds each method returned.  Enumeration and the
--   sweep are both exact, so either serves as the accuracy reference; the
--   sweep is the one that scales, so it is preferred when enumeration is
--   skipped.
data BenchResult = BenchResult
  { brN        :: Int
  , brExact    :: Maybe (Double, (Double, Double))
  , brSymbolic :: Maybe (Double, (Double, Double))
  , brSweep    :: Maybe (Double, (Double, Double))
  , brApprox   :: (Double, (Double, Double))
  , brGrad     :: (Double, (Double, Double))
  }

data BenchConfig = BenchConfig
  { bcReps         :: Int        -- ^ median over this many reps
  , bcGradSteps    :: Int        -- ^ gradient-descent step count
  , bcGradLR       :: Double     -- ^ gradient-descent learning rate
  , bcMaxExactN    :: Maybe Int  -- ^ skip exact enumeration when @N > this@
  , bcMaxSymbolicN :: Maybe Int  -- ^ skip symbolic when @N > this@
  , bcMaxSweepN    :: Maybe Int  -- ^ skip the sweep when @N > this@
  , bcGradBounds   :: Bool       -- ^ run gradient in both directions
  , bcGcBetween    :: Bool       -- ^ 'performGC' before each timed rep
  }

-- | Defaults tuned for the Ellsberg-style benches (fast individual reps,
--   high-dimensional gradient landscapes).  Slower benches (e.g. Robot)
--   override 'bcGradSteps', 'bcGradLR', and 'bcGradBounds' to suit.
defaultConfig :: BenchConfig
defaultConfig = BenchConfig
  { bcReps         = 10
  , bcGradSteps    = 30
  , bcGradLR       = 0.3
  , bcMaxExactN    = Just 20
  , bcMaxSymbolicN = Just 20
  , bcMaxSweepN    = Nothing
  , bcGradBounds   = True
  , bcGcBetween    = True
  }

-- ---------------------------------------------------------------------------
-- Pipeline
-- ---------------------------------------------------------------------------

-- | Run every case, emitting CSV (header + per-case rows) to stdout in real-time.
runAll :: BenchConfig -> [BenchCase] -> IO ()
runAll cfg cs = do
  putStrLn csvHeader
  hFlush stdout
  mapM_ (\c -> runBench cfg c >>= emitCsvRow) cs

-- | Run a single benchmark case, timing each inference method and
--   returning their medians and bounds.
runBench :: BenchConfig -> BenchCase -> IO BenchResult
runBench cfg (BenchCase n prog predicate) = do
  let skip sel  = maybe False (n >) (sel cfg)
      steps     = bcGradSteps cfg
      lr        = bcGradLR cfg
      timeMaybe sel compute
        | skip sel  = return Nothing
        | otherwise = Just <$> timeFresh cfg compute
  tExact    <- timeMaybe bcMaxExactN (\() -> intervalProbability prog predicate)
  tSymbolic <- timeMaybe bcMaxSymbolicN
                 (\() -> intervalProbabilitySymbolic prog predicate)
  tSweep    <- timeMaybe bcMaxSweepN (\() -> intervalProbabilitySweep prog predicate)
  tApprox   <- timeFresh cfg (\() -> intervalProbabilityApprox prog predicate)
  tGrad     <- timeFresh cfg $ \() ->
    if bcGradBounds cfg
      then gradientBounds steps lr prog predicate
      else let (_, v) = optimizeProbability prog predicate steps lr
           in (v, v)
  return (BenchResult n tExact tSymbolic tSweep tApprox tGrad)

-- | Gradient-descent bounds.
gradientBounds :: Ord a => Int -> Double -> Imp g a -> (a -> Bool) -> (Double, Double)
gradientBounds nSteps lr prog predicate =
  let (_, pMax) = optimizeProbability prog predicate nSteps   lr
      (_, pMin) = optimizeProbability prog predicate nSteps (-lr)
  in (pMin, pMax)

-- ---------------------------------------------------------------------------
-- Timing
-- ---------------------------------------------------------------------------

-- | Median wall-clock time (in seconds) of @bcReps@ fresh evaluations of
--   the supplied nullary function, with the bounds it returned.
timeFresh :: BenchConfig -> (() -> (Double, Double)) -> IO (Double, (Double, Double))
timeFresh cfg compute = do
  let rep = do
        when (bcGcBetween cfg) performGC
        timeIt $ let (a, b) = compute () in a `seq` b `seq` return (a, b)
  -- Every rep computes the same bounds, so one untimed rep supplies them.
  (bounds, t0) <- rep
  ts <- map snd <$> replicateM (bcReps cfg - 1) rep
  return (median (t0 : ts), bounds)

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

-- | CSV column header.  @abs_err@ is the larger of the two bound
--   deviations from the exact method named in @ref@, and is @NaN@ for that
--   method itself: a method cannot measure its own accuracy.
csvHeader :: String
csvHeader = "N,method,time_s,lo,hi,abs_err,ref"

-- | One CSV row per method for a single result.
emitCsvRow :: BenchResult -> IO ()
emitCsvRow r = do
  -- Enumeration and the sweep are both exact; the sweep also runs at sizes
  -- enumeration is skipped at.
  let reference = case (brExact r, brSweep r) of
        (Just (_, b), _) -> Just ("exact", b)
        (_, Just (_, b)) -> Just ("sweep", b)
        _                -> Nothing
      row name = putStrLn . rowFor (brN r) reference name
  row "exact"    (brExact r)
  row "symbolic" (brSymbolic r)
  row "sweep"    (brSweep r)
  row "interval" (Just (brApprox r))
  row "gradient" (Just (brGrad r))
  hFlush stdout

-- | A single CSV row, with @NaN@ for a method that did not run.
rowFor :: Int -> Maybe (String, (Double, Double)) -> String
       -> Maybe (Double, (Double, Double)) -> String
rowFor n reference name entry = case entry of
  Nothing -> prefix ++ "NaN,NaN,NaN,NaN," ++ refName
  Just (t, (lo, hi)) ->
    prefix ++ show t ++ "," ++ show lo ++ "," ++ show hi ++ ","
           ++ err lo hi ++ "," ++ refName
  where
    prefix = show n ++ "," ++ name ++ ","
    refName = maybe "none" fst reference
    err lo hi = case reference of
      Just (refM, (rLo, rHi)) | refM /= name ->
        show (max (abs (lo - rLo)) (abs (hi - rHi)))
      _ -> "NaN"
