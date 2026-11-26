{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Shared Haskell iteration driver for the native-vs-JVM benchmark suite.
-- Compiled for both native GHC and JVM-GHC targets. A Java launcher starts
-- the program once; this driver never relinks the JAR, recreates a
-- classloader, or resets the runtime between iterations.
--
-- Portable-surface note (Track F live execution): every helper in this
-- module is plain structural recursion over lists with explicit pattern
-- matching, 'Int'/'Word64' arithmetic, and the small mapped IO surface
-- ('getArgs', 'hPutStr'/'hPutStrLn' on 'stdout'/'stderr', 'writeFile',
-- 'hSetBuffering', 'getMonotonicTimeNSec', 'die'). In particular there
-- is no 'Text.Printf' (its desugared formatter machine is not backend
-- portable) and no 'Read' class parsing (the 'ReadP' machine is not
-- backend portable): decimal rendering goes through 'showIntDec' /
-- 'showWord64Dec' and decimal parsing through 'parseDec' below,
-- byte-for-byte identical to the 'printf'/'read' forms they replace
-- on all valid runner inputs (plain non-negative decimals).
--
-- Hot-loop inline discipline: the timed region is exactly
-- @mapM (runIteration runBench) seeds@ (two clock reads plus one
-- strictly-evaluated kernel call per element). 'seedFor', 'mix',
-- 'maskResult', and 'runIteration' are 'INLINE' so the probe stays tiny
-- and allocation-free on both native GHC and JVM-GHC; every cold helper
-- (argv parsing, decimal rendering, result/sidecar emission, seed-list
-- construction) is 'NOINLINE' so cold formatting bodies can never be
-- inlined into 'runBenchmark''s hot caller and blow its C2/Graal inline
-- budget. Seeds are built by the single-pass fused 'seedRange' (one
-- list, identical values to the old @map seedFor [lo..hi]@ pipeline)
-- rather than a double-allocating @map ... (rangeList ...)@ shape, so
-- pre-timing heap state matches on every backend without relying on
-- list fusion in the JVM target.
module BenchmarkHarness
  ( Params (..)
  , defaultParams
  , seedFor
  , blackbox
  , mix
  , maskResult
  , parseDec
  , parseParam
  , showIntDec
  , showWord64Dec
  , lookupExtra
  , runBenchmark
  ) where

import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits ((.&.))
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hPutStr, hPutStrLn, stderr, stdout, hSetBuffering, BufferMode (LineBuffering))

-- | Driver parameters. Immutable inputs are prepared once via 'prepare';
-- per-iteration mutable state is created inside the kernel.
data Params = Params
  { pSeedBase   :: !Int               -- ^ Runtime seed base; same across runtimes.
  , pWarmup     :: !Int               -- ^ W warmup iterations (excluded from report).
  , pIterations :: !Int               -- ^ N measured iterations.
  , pMetricsOut :: !(Maybe FilePath)  -- ^ Sidecar metrics file (outside timed region).
  , pExtra      :: ![(String, String)] -- ^ Benchmark-specific key/value args.
  }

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
-- INLINE: hot, called once per timed iteration via the seed list.
{-# INLINE seedFor #-}
seedFor :: Int -> Int -> Int
seedFor !seedBase !i = 1 + ((seedBase + 104729 * i) `mod` 2147483646)

-- | Opaque application boundary. NOINLINE alone does not prevent CAF
-- sharing or loop-invariant elimination; every kernel must keep genuine
-- seed dependence in its expensive computation.
{-# NOINLINE blackbox #-}
blackbox :: Int -> Int
blackbox x = x

-- | Noncryptographic modular fold over per-iteration results:
-- @mix(c, x) = (1664525*c + x + 1013904223) mod 2^64@.
-- Word64 arithmetic wraps mod 2^64 by definition.
-- INLINE: hot checksum fold over the measured results.
{-# INLINE mix #-}
mix :: Word64 -> Int -> Word64
mix !c !x = 1664525 * c + fromIntegral x + 1013904223

-- | Final masking of the accumulated checksum.
-- INLINE: trivial hot bitmask on the measured checksum.
{-# INLINE maskResult #-}
maskResult :: Word64 -> Word64
maskResult !c = c .&. 0x7fffffff

-- | Hand-rolled decimal parse (@read @Int@ without the 'ReadP'
-- machine): optional leading '-', then one or more ASCII digits.
-- Anything else (empty input, whitespace, signs mid-string,
-- non-digits, trailing junk) fails loudly via 'error', matching the
-- old 'read'-based behavior of exiting nonzero on malformed argv.
-- Valid runner argv (plain non-negative decimals) parses exactly.
-- NOINLINE: cold (argv parsing runs once, outside the timed region).
{-# NOINLINE parseDec #-}
parseDec :: String -> Int
parseDec s0 = case s0 of
  ('-' : rest) -> negate (parseDigits rest)
  _ -> parseDigits s0
  where
    parseDigits :: String -> Int
    parseDigits s = case s of
      [] -> error "BenchmarkHarness.parseDec: empty input"
      _ -> goDec 0 s
    goDec :: Int -> String -> Int
    goDec !acc [] = acc
    goDec !acc (c : cs)
      | c >= '0' && c <= '9' = goDec (acc * 10 + decDigit c) cs
      | otherwise =
          error "BenchmarkHarness.parseDec: non-digit input"
    decDigit :: Char -> Int
    decDigit c = case c of
      '0' -> 0
      '1' -> 1
      '2' -> 2
      '3' -> 3
      '4' -> 4
      '5' -> 5
      '6' -> 6
      '7' -> 7
      '8' -> 8
      _ -> 9

-- | Decimal digit character (shared by the renderers below).
decChar :: Int -> Char
decChar d = case d of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  _ -> '9'

-- | Hand-rolled @show @Int@ (the old 'show' routes through 'Integer'
-- for some instances and needs the non-portable 'itos' worker):
-- exact for every 'Int', including 'minBound', by dividing on the
-- original sign side so no negation can overflow. Byte-identical to
-- 'show' on all inputs, including 'minBound'/'maxBound'.
-- NOINLINE: cold (result/sidecar rendering runs after the timed region).
{-# NOINLINE showIntDec #-}
showIntDec :: Int -> String
showIntDec n
  | n >= 0 = posDigits n []
  | otherwise = '-' : negDigits n []
  where
    posDigits :: Int -> String -> String
    posDigits q acc = case quotRem q 10 of
      (0, r) -> decChar r : acc
      (q', r) -> posDigits q' (decChar r : acc)
    negDigits :: Int -> String -> String
    negDigits q acc = case quotRem q 10 of
      (0, r) -> decChar (negate r) : acc
      (q', r) -> negDigits q' (decChar (negate r) : acc)

-- | Hand-rolled @show @Word64@: exact decimal rendering, no
-- 'Integer' involved (the old 'show' routes 'Word64' through
-- 'Integer', which the portable surface does not provide).
-- NOINLINE: cold (result/sidecar rendering runs after the timed region).
{-# NOINLINE showWord64Dec #-}
showWord64Dec :: Word64 -> String
showWord64Dec w = posDigitsW w []
  where
    posDigitsW :: Word64 -> String -> String
    posDigitsW q acc = case quotRem q 10 of
      (0, r) -> decChar (fromIntegral r) : acc
      (q', r) -> posDigitsW q' (decChar (fromIntegral r) : acc)

-- | String append as explicit home-module recursion (the old '(++)'
-- needs a backend mapping; every use below goes through here so the
-- portable surface stays closed).
-- NOINLINE: cold (rendering only; never on the timed path).
{-# NOINLINE appendChars #-}
appendChars :: String -> String -> String
appendChars [] ys = ys
appendChars (c : cs) ys = c : appendChars cs ys

-- | Kernel parameter helper: decimal-parse the named extra, defaulting
-- exactly like the old @maybe def read (lookup key (pExtra p))@ form.
-- Kernels should prefer this over 'read'/'lookup' so every target
-- backend only needs the portable surface documented above.
-- NOINLINE: cold (called once per parameter during 'prepare').
{-# NOINLINE parseParam #-}
parseParam :: Params -> String -> Int -> Int
parseParam p key def = parseDec (lookupExtra key (showIntDec def) p)

-- | Time one kernel invocation strictly. No IO printing, JSON formatting,
-- or sidecar writes occur inside the timed interval.
-- INLINE: the single hottest function in the module; must specialize
-- into the @mapM@ loop as two clock reads plus one strictly-evaluated
-- kernel call with no extra closure allocation.
{-# INLINE runIteration #-}
runIteration :: (Int -> IO Int) -> Int -> IO (Int, Word64)
runIteration runBench !seed = do
  t0 <- getMonotonicTimeNSec
  !result <- runBench (blackbox seed) >>= evaluate
  t1 <- getMonotonicTimeNSec
  pure (result, t1 - t0)

-- | Split one @--flag=value@ argv token (explicit recursion; the old
-- 'break (== \'=\')' form needs the non-portable list worker).
-- NOINLINE: cold (argv parsing runs once, outside the timed region).
{-# NOINLINE splitEqArg #-}
splitEqArg :: String -> [String]
splitEqArg a = case splitEqGo a [] of
  (k, Nothing) -> [k]
  (k, Just v) -> [k, v]
  where
    splitEqGo :: String -> String -> (String, Maybe String)
    splitEqGo [] acc = (revList acc, Nothing)
    splitEqGo ('=' : rest) acc = (revList acc, Just rest)
    splitEqGo (c : cs) acc = splitEqGo cs (c : acc)

-- | List reverse as explicit home-module recursion.
-- NOINLINE: cold (argv parsing only).
{-# NOINLINE revList #-}
revList :: [a] -> [a]
revList xs = go xs []
  where
    go :: [a] -> [a] -> [a]
    go [] acc = acc
    go (y : ys) acc = go ys (y : acc)

-- | 'concatMap' over the split tokens as explicit home-module
-- recursion with an explicit append.
-- NOINLINE: cold (argv parsing runs once, outside the timed region).
{-# NOINLINE concatSplit #-}
concatSplit :: [String] -> [String]
concatSplit [] = []
concatSplit (x : xs) = appendStrings (splitEqArg x) (concatSplit xs)
  where
    appendStrings :: [String] -> [String] -> [String]
    appendStrings [] ys = ys
    appendStrings (z : zs) ys = z : appendStrings zs ys

{-# NOINLINE parseArgs #-}
parseArgs :: [String] -> IO Params
parseArgs raw = goArgs defaultParams (concatSplit raw)
  where
    goArgs p [] = pure p
    goArgs p ("--warmup" : n : rest) = goArgs (p { pWarmup = parseDec n }) rest
    goArgs p ("--iterations" : n : rest) = goArgs (p { pIterations = parseDec n }) rest
    goArgs p ("--seed" : s : rest) = goArgs (p { pSeedBase = parseDec s }) rest
    goArgs p ("--metrics-out" : f : rest) = goArgs (p { pMetricsOut = Just f }) rest
    goArgs p (flag : val : rest)
      | isDashDash flag =
          goArgs (p { pExtra = snocExtra (pExtra p) (dropTwo flag, val) }) rest
      | otherwise = do
          hPutStrLn stderr (appendChars "benchmark: ignoring positional argument: " flag)
          goArgs p (val : rest)
    goArgs p [flag] = do
      hPutStrLn stderr (appendChars "benchmark: ignoring positional argument: " flag)
      pure p
    -- | @"--"@ prefix test without 'take'/'isPrefixOf'.
    isDashDash :: String -> Bool
    isDashDash ('-' : '-' : _) = True
    isDashDash _ = False
    -- | 'drop 2' without the list worker.
    dropTwo :: String -> String
    dropTwo (_ : _ : rest) = rest
    dropTwo _ = []
    -- | Snoc without '(++)'.
    snocExtra :: [(String, String)] -> (String, String) -> [(String, String)]
    snocExtra [] kv = [kv]
    snocExtra (kv : kvs) kv2 = kv : snocExtra kvs kv2

{-# NOINLINE lookupExtra #-}
lookupExtra :: String -> String -> Params -> String
lookupExtra key def p = goLookup (pExtra p)
  where
    goLookup [] = def
    goLookup ((k, v) : rest)
      | k == key = v
      | otherwise = goLookup rest

-- | Render one @"s r"@ result line (the old 'printf "%d %d\n"'
-- form); newline-exact output goes through 'hPutStr'/'hPutStrLn'.
-- NOINLINE: cold (stdout rendering runs after the timed region).
{-# NOINLINE putResultLine #-}
putResultLine :: Int -> Int -> IO ()
putResultLine s r = do
  hPutStr stdout (showIntDec s)
  hPutStr stdout " "
  hPutStrLn stdout (showIntDec r)

-- | Render the checksum line (the old 'printf "checksum %d\n"' form).
-- NOINLINE: cold (stdout rendering runs after the timed region).
{-# NOINLINE putChecksumLine #-}
putChecksumLine :: Word64 -> IO ()
putChecksumLine c = hPutStrLn stdout (appendChars "checksum " (showWord64Dec c))

-- | Render one sidecar sample line (the old
-- @printf "sample %d seed=%d result=%d wall_ns=%d"@ form).
-- NOINLINE: cold (sidecar rendering runs after the timed region).
{-# NOINLINE sampleLine #-}
sampleLine :: Int -> Int -> Int -> Word64 -> String
sampleLine i s r d =
  appendChars "sample " (appendChars (showIntDec i)
    (appendChars " seed=" (appendChars (showIntDec s)
      (appendChars " result=" (appendChars (showIntDec r)
        (appendChars " wall_ns=" (showWord64Dec d)))))))

-- | 'unlines' over the sidecar block (explicit recursion).
-- NOINLINE: cold (sidecar rendering runs after the timed region).
{-# NOINLINE unlinesSidecar #-}
unlinesSidecar :: [String] -> String
unlinesSidecar [] = []
unlinesSidecar (l : ls) = appendChars (appendChars l "\n") (unlinesSidecar ls)

-- | Fused single-pass seed schedule (cold; runs once before the timed
-- region). Builds @[seedFor base i | i <- [lo..hi]]@ in one pass, so
-- the pre-timing heap holds exactly one seed list -- the same shape the
-- pre-regression @map seedFor [lo..hi]@ pipeline produced on native via
-- list fusion -- without relying on fusion in the JVM target.
-- NOINLINE: cold (seed construction runs once, outside the timed region;
-- outlining keeps its recursion out of 'runBenchmark''s inline budget).
{-# NOINLINE seedRange #-}
seedRange :: Int -> Int -> Int -> [Int]
seedRange !base !lo !hi
  | lo > hi = []
  | otherwise = go lo
  where
    go :: Int -> [Int]
    go !i
      | i > hi = []
      | otherwise = seedFor base i : go (i + 1)

-- | Append two line blocks (explicit recursion; avoids '(++)').
-- NOINLINE: cold (sidecar rendering runs after the timed region).
{-# NOINLINE appendLists #-}
appendLists :: [String] -> [String] -> [String]
appendLists [] ys = ys
appendLists (l : ls) ys = l : appendLists ls ys

-- | 'zipWith' the sample renderer over @[(seed, (result, dt))]@.
-- NOINLINE: cold (sidecar rendering runs after the timed region).
{-# NOINLINE zipSamples #-}
zipSamples :: [(Int, (Int, Word64))] -> Int -> [String]
zipSamples [] _ = []
zipSamples ((s, (r, d)) : rest) i =
  sampleLine i s r d : zipSamples rest (i + 1)

-- | Deterministic result vector on stdout (cold; after the timed region).
-- Outlined so the per-line 'putResultLine' rendering never inlines into
-- the hot caller.
{-# NOINLINE printResults #-}
printResults :: [(Int, Int)] -> IO ()
printResults [] = pure ()
printResults ((s, r) : rest) = putResultLine s r >> printResults rest

-- | Sidecar metrics block (cold; after the timed region, never on
-- application stdout). Outlined so the whole 'sampleLine'/'zipSamples'/
-- 'unlinesSidecar' rendering tree stays out of the hot caller.
{-# NOINLINE writeSidecar #-}
writeSidecar :: FilePath -> String -> Int -> Int -> Int -> String -> [(Int, (Int, Word64))] -> IO ()
writeSidecar path name w n base extra timed =
  writeFile path (unlinesSidecar
    (appendLists
      [ appendChars "benchmark " name
      , appendChars "warmup " (showIntDec w)
      , appendChars "iterations " (showIntDec n)
      , appendChars "seed_base " (showIntDec base)
      ]
      (appendLists
        (if null extra then [] else [appendChars "note " extra])
        (zipSamples timed 0))))

-- | Shared driver entry point.
-- @runBenchmark name prepare@ parses parameters, prepares immutable inputs
-- once, runs W warmup iterations, runs N measured iterations, then prints
-- deterministic result records after the timed region and writes timings to
-- the sidecar metrics file. Exits through the normal product shutdown path.
--
-- The timed region is exactly @mapM (runIteration runBench) seeds@: two
-- 'getMonotonicTimeNSec' reads plus one strictly-evaluated kernel call per
-- element. Seeds are precomputed by 'seedRange' before timing; result and
-- sidecar rendering ('printResults'/'writeSidecar') run strictly after.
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
  -- Seeds are precomputed (as before the regression); the per-element
  -- closure only applies the INLINE timed probe.
  let !base = pSeedBase params
      warm = seedRange base 0 (w - 1)
  mapM_ (\s -> runIteration runBench s >> pure ()) warm
  -- Measured iterations: retain every result and timing.
  let seeds = seedRange base w (w + n - 1)
  timed <- mapM (runIteration runBench) seeds
  let results = map fst timed
      checksum = foldl mix 0 results
  -- Deterministic result vector on stdout (decimal, LF endings).
  printResults (zip seeds results)
  putChecksumLine (maskResult checksum)
  -- Sidecar metrics outside the timed region; never on application stdout.
  case pMetricsOut params of
    Nothing -> pure ()
    Just path -> do
      let extra = lookupExtra "note" "" params
      writeSidecar path name w n base extra (zip seeds timed)
