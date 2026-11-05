{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Shared Haskell iteration driver for the native-vs-JVM benchmark suite.
-- Compiled for both native GHC and JVM-GHC targets. A Java launcher starts
-- the program once; this driver never relinks the JAR, recreates a
-- classloader, or resets the runtime between iterations.
module BenchmarkHarness
  ( Params (..)
  , defaultParams
  , seedFor
  , blackbox
  , mix
  , maskResult
  , runBenchmark
  ) where

import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits ((.&.))
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hPutStrLn, stderr, stdout, hSetBuffering, BufferMode (LineBuffering))
import Text.Printf (printf)

-- | Driver parameters. Immutable inputs are prepared once via 'prepare';
-- per-iteration mutable state is created inside the kernel.
data Params = Params
  { pSeedBase   :: !Int               -- ^ Runtime seed base; same across runtimes.
  , pWarmup     :: !Int               -- ^ W warmup iterations (excluded from report).
  , pIterations :: !Int               -- ^ N measured iterations.
  , pMetricsOut :: !(Maybe FilePath)  -- ^ Sidecar metrics file (outside timed region).
  , pExtra      :: ![(String, String)] -- ^ Benchmark-specific key/value args.
  } deriving (Show)

defaultParams :: Params
defaultParams = Params
  { pSeedBase = 0
  , pWarmup = 5
  , pIterations = 15
  , pMetricsOut = Nothing
  , pExtra = []
  }

-- | Deterministic seed schedule shared by native, Temurin, and GraalVM:
-- @seed(i) = 1 + ((seed_base + 104729*i) mod 2147483646)@.
seedFor :: Int -> Int -> Int
seedFor seedBase i = 1 + ((seedBase + 104729 * i) `mod` 2147483646)

-- | Opaque application boundary. NOINLINE alone does not prevent CAF
-- sharing or loop-invariant elimination; every kernel must keep genuine
-- seed dependence in its expensive computation.
{-# NOINLINE blackbox #-}
blackbox :: Int -> Int
blackbox x = x

-- | Noncryptographic modular fold over per-iteration results:
-- @mix(c, x) = (1664525*c + x + 1013904223) mod 2^64@.
-- Word64 arithmetic wraps mod 2^64 by definition.
mix :: Word64 -> Int -> Word64
mix c x = 1664525 * c + fromIntegral x + 1013904223

-- | Final masking of the accumulated checksum.
maskResult :: Word64 -> Word64
maskResult c = c .&. 0x7fffffff

-- | Time one kernel invocation strictly. No IO printing, JSON formatting,
-- or sidecar writes occur inside the timed interval.
runIteration :: (Int -> IO Int) -> Int -> IO (Int, Word64)
runIteration runBench seed = do
  t0 <- getMonotonicTimeNSec
  !result <- runBench (blackbox seed) >>= evaluate
  t1 <- getMonotonicTimeNSec
  pure (result, t1 - t0)

parseArgs :: [String] -> IO Params
parseArgs raw = go defaultParams (concatMap splitEq raw)
  where
    -- Accept both "--flag value" and "--flag=value" spellings.
    splitEq a = case break (== '=') a of
      (k, '=' : v) -> [k, v]
      _ -> [a]
    go p [] = pure p
    go p ("--warmup" : n : rest) = go (p { pWarmup = read n }) rest
    go p ("--iterations" : n : rest) = go (p { pIterations = read n }) rest
    go p ("--seed" : s : rest) = go (p { pSeedBase = read s }) rest
    go p ("--metrics-out" : f : rest) = go (p { pMetricsOut = Just f }) rest
    go p (flag : val : rest)
      | "--" `isPrefixOf` flag =
          go (p { pExtra = pExtra p ++ [(drop 2 flag, val)] }) rest
      | otherwise = do
          hPutStrLn stderr ("benchmark: ignoring positional argument: " ++ flag)
          go p (val : rest)
    go p [flag] = do
      hPutStrLn stderr ("benchmark: ignoring positional argument: " ++ flag)
      pure p
    isPrefixOf pre s = take (length pre) s == pre

lookupExtra :: String -> String -> Params -> String
lookupExtra key def p = maybe def id (lookup key (pExtra p))

-- | Shared driver entry point.
-- @runBenchmark name prepare@ parses parameters, prepares immutable inputs
-- once, runs W warmup iterations, runs N measured iterations, then prints
-- deterministic result records after the timed region and writes timings to
-- the sidecar metrics file. Exits through the normal product shutdown path.
runBenchmark :: String -> (Params -> IO (Int -> IO Int)) -> IO ()
runBenchmark name prepare = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  params <- parseArgs args
  let w = pWarmup params
      n = pIterations params
  when (w < 0 || n <= 0) $
    die "benchmark: --warmup must be >= 0 and --iterations must be > 0"
  runBench <- prepare params
  -- Warmup: fresh seed-dependent work, results forced but discarded.
  let warmSeeds = map (seedFor (pSeedBase params)) [0 .. w - 1]
  mapM_ (\s -> runIteration runBench s >> pure ()) warmSeeds
  -- Measured iterations: retain every result and timing.
  let seeds = map (seedFor (pSeedBase params)) [w .. w + n - 1]
  timed <- mapM (runIteration runBench) seeds
  let results = map fst timed
      dts = map snd timed
      checksum = foldl mix 0 results
  -- Deterministic result vector on stdout (decimal, LF endings).
  mapM_ (\(s, r) -> printf "%d %d\n" s r) (zip seeds results)
  printf "checksum %d\n" (maskResult checksum :: Word64)
  -- Sidecar metrics outside the timed region; never on application stdout.
  case pMetricsOut params of
    Nothing -> pure ()
    Just path -> do
      let extra = lookupExtra "note" "" params
      writeFile path (unlines
        ( [ "benchmark " ++ name
          , "warmup " ++ show w
          , "iterations " ++ show n
          , "seed_base " ++ show (pSeedBase params)
          ]
          ++ (if null extra then [] else ["note " ++ extra])
          ++ [ printf "sample %d seed=%d result=%d wall_ns=%d" i s r d
             | (i, (s, (r, d))) <- zip [0 :: Int ..] (zip seeds timed) ]
        ))
