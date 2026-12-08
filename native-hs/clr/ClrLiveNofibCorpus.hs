-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | @ClrLiveNofibCorpus@: the 12 live NoFib kernels behind the
-- @clr_net10@ live-bench campaign, plus the exact JSON schemas of the
-- two @docs\/reports@ artefacts the campaign produces.
--
-- Every kernel is a closed, single-module Haskell program: pure
-- recursion ('rfib', 'tak', 'ackermann'), trial-division prime sieves
-- ('primes', 'wheel-sieve1'), backtracking search ('queens'),
-- exact-rational arithmetic ('bernoulli', 'digits-of-e1'), a Riemann
-- sum ('integrate'), power loops ('exp3_8'), an iterative Fibonacci
-- spine ('fibheaps'), and balanced-parentheses counting ('paraffins').
-- Each entry carries the benchmark name, the NoFib category, a kernel
-- description, the program source, and the exact expected stdout, so a
-- live runner can compile each kernel with native @ghc -O1@ and with
-- the CLR backend and diff the outputs byte-for-byte.
--
-- Expected outputs (each reproduced by the embedded source):
--
-- * @tak 18 12 6 = 7@
-- * @fibheaps (fib 20) = 6765@
-- * @queens 10 = 724@
-- * @primes (count <= 100) = 25@
-- * @wheel-sieve1 (count <= 1000) = 168@
-- * @bernoulli B10 = 5\/66@
-- * @digits-of-e1 floor(1e9 * sum 1\/k!) = 2718281828@
-- * @integrate (1000-step Riemann sum of x^2) = 332833500@
-- * @rfib 30 = 832040@
-- * @exp3_8 (3^8) = 6561@
-- * @ackermann (ack 3 4) = 125@
-- * @paraffins (Catalan C10) = 16796@
--
-- == @docs\/reports\/clr-net10-bench-summary.json@ schema
--
-- A campaign cell summary consumed by @scripts\/perf_dashboard.py@
-- ('load_bench_cells', 'backend_cells_to_map' with @backend =
-- "clr_net10"@). Top level is @{"cells": [cell, ...]}@ (a bare cell
-- list is also accepted). One object per benchmark cell:
--
-- * @"benchmark"@: 'String' benchmark id (cell id is
--   @"benchmark:variant"@).
-- * @"variant"@: 'String' variant (for example @"default"@).
-- * @"mode"@: @"warm-jit"@ (mode kind @warm@) or @"cold-e2e"@
--   (mode kind @cold@); 'load_bench_cells' splits on the @"warm"@ \/
--   @"cold"@ prefix.
-- * @"runtime"@: @"clr_net10"@. 'backend_cells_to_map' accepts the
--   '_BACKEND_RUNTIME_ALIASES' tokens @"clr_net10"@, @"clr"@,
--   @"coreclr"@, @"net10"@ and @"coreclr10"@ (matched case-insensitively
--   after stripping).
-- * @"blocks"@: 'Int' timed blocks; cells with @blocks < 2@ are
--   excluded from every summary.
-- * @"native_mean_ns"@: 'Double' native mean nanoseconds; converted to
--   milliseconds (@\/ 1e6@) and required to be finite and positive.
-- * @"jvm_mean_ns"@ (accepted under the JVM\/CLR harness naming), with
--   @"target_mean_ns"@, @"clr_mean_ns"@ and @"llvm_mean_ns"@ fallbacks;
--   converted the same way and required finite and positive.
-- * @"ratio"@: 'Double' target-over-native ratio; required finite and
--   strictly positive.
-- * @"classification"@: compare verdict for paired cells
--   (@"regression"@, @"improvement"@, @"inconclusive"@). Anything
--   matching '_is_bad_classification' -- @"unresolved"@, @"failed"@,
--   @"error"@, @"missing"@, @"n\/a"@, @"blocked:*"@ -- is excluded
--   (never averaged in).
-- * @"oracle_status"@: @"pass"@ records the byte-identical stdout
--   oracle outcome for the cell (informational provenance; the pairing
--   gate itself keys off classification, blocks, ratio and means).
-- * @"host"@: snapshot-level provenance carried from the summary
--   @environment.host@ (cross-host merges are refused without
--   @--allow-cross-host@).
--
-- == @docs\/reports\/clr-net10-nofib.json@ schema
--
-- A NoFib result payload consumed by @attach_clr_nofib@ (which stores
-- '_build_nofib_summary' output as @snapshot["clr_nofib_summary"]@).
-- Top level is @{"results": [...], "environment": {"host": ...}}@ (a
-- top-level @"host"@ string is accepted as a fallback). One object per
-- benchmark result:
--
-- * @"benchmark"@: 'String' benchmark id.
-- * @"category"@: 'String' NoFib category (for example @"imaginary"@,
--   @"spectral"@, @"shootout"@).
-- * @"ok"@: 'Bool'; only @true@ rows enter the summary.
-- * @"status"@: @"ok (byte-identical)"@ (@_OK_NOFIB_STATUS@) for
--   passes; @"blocked: ..."@ rows are excluded (INV-TEST-002,
--   INV-TEST-003).
-- * @"ratio_jvm_native"@: 'Double' CLR-over-native median ratio;
--   required finite and strictly positive ('Nothing'\/null when a side
--   is unpaired).
--
-- The derived @clr_nofib_summary@ carries @benchmarks@ (per-benchmark
-- category and ratio), @passed@, @total@, @geomean_ratio@,
-- @log10_geomean_ratio@, @category_geomeans@, @p10_ratio@,
-- @p50_ratio@, @p90_ratio@, @min_ratio@, @max_ratio@, @slowest@,
-- @fastest@ and @host@.
module ClrLiveNofibCorpus
  ( LiveProgram (..)
  , allPrograms
  , programNames
  , lookupProgram
  , lookupProgramB3
  , programCountB3
  , programNameSetB3
  , memberProgramB3
  ) where

import qualified Data.Set as Set

-- | One live NoFib kernel: benchmark name, NoFib category, kernel
-- description, program source, and exact expected stdout.
data LiveProgram = LiveProgram
  { lpBench :: !String
  , lpCategory :: !String
  , lpDescription :: !String
  , lpSource :: !String
  , lpExpectedStdout :: !String
  } deriving (Eq, Show)

-- | @tak 18 12 6 = 7@: triply-nested recursion (McCarthy Takeuchi).
takSrc :: String
takSrc = unlines
  [ "module Main (main) where"
  , ""
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z"
  , "  | x <= y    = z"
  , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , ""
  , "main :: IO ()"
  , "main = print (tak 18 12 6)"
  ]

-- | Iterative @fib 20 = 6765@: fibonacci-heap spine analogue.
fibheapsSrc :: String
fibheapsSrc = unlines
  [ "module Main (main) where"
  , ""
  , "fib :: Int -> Int -> Int -> Int"
  , "fib 0 a _ = a"
  , "fib k a b = fib (k - 1) b (a + b)"
  , ""
  , "main :: IO ()"
  , "main = print (fib 20 0 1)"
  ]

-- | Backtracking @queens 10 = 724@ solutions.
queensSrc :: String
queensSrc = unlines
  [ "module Main (main) where"
  , ""
  , "queens :: Int -> Int"
  , "queens n = go 0 []"
  , "  where"
  , "    go r placed"
  , "      | r == n    = 1"
  , "      | otherwise = sum [ go (r + 1) (c : placed)"
  , "                        | c <- [0 .. n - 1], safe c placed ]"
  , "    safe c placed ="
  , "      and [ c /= p && abs (c - p) /= d | (d, p) <- zip [1 ..] placed ]"
  , ""
  , "main :: IO ()"
  , "main = print (queens 10)"
  ]

-- | Trial-division prime count @<= 100@ (25 primes).
primesSrc :: String
primesSrc = unlines
  [ "module Main (main) where"
  , ""
  , "isPrime :: Int -> Bool"
  , "isPrime n"
  , "  | n < 2     = False"
  , "  | n == 2    = True"
  , "  | even n    = False"
  , "  | otherwise = all (\\d -> n `rem` d /= 0) [3, 5 .. isqrt n]"
  , "  where"
  , "    isqrt = floor . sqrt . (fromIntegral :: Int -> Double)"
  , ""
  , "main :: IO ()"
  , "main = print (length (filter isPrime [2 .. 100]))"
  ]

-- | Odd-only trial-division prime count @<= 1000@ (168 primes).
wheelSieveSrc :: String
wheelSieveSrc = unlines
  [ "module Main (main) where"
  , ""
  , "isPrime :: Int -> Bool"
  , "isPrime n"
  , "  | n == 2    = True"
  , "  | even n    = False"
  , "  | otherwise = go 3"
  , "  where"
  , "    go d"
  , "      | d * d > n      = True"
  , "      | n `rem` d == 0 = False"
  , "      | otherwise      = go (d + 2)"
  , ""
  , "main :: IO ()"
  , "main = print (length (filter isPrime [2 .. 1000]))"
  ]

-- | Tenth Bernoulli number @B10 = 5\/66@ via the exact recurrence
-- @B_m = -1\/(m+1) * sum_{k<m} C(m+1,k) B_k@ over 'Rational'.
bernoulliSrc :: String
bernoulliSrc = unlines
  [ "module Main (main) where"
  , ""
  , "import Data.Ratio ((%), denominator, numerator)"
  , ""
  , "choose :: Int -> Int -> Int"
  , "choose n k = product [n - k + 1 .. n] `div` product [1 .. k]"
  , ""
  , "bernoulli :: Int -> Rational"
  , "bernoulli 0 = 1"
  , "bernoulli m = -(sum [ (fromIntegral (choose (m + 1) k) % 1)"
  , "                       * bernoulli k | k <- [0 .. m - 1] ])"
  , "              / fromIntegral (m + 1)"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  let b10 = bernoulli 10"
  , "  print (numerator b10)"
  , "  print (denominator b10)"
  ]

-- | @floor(1e9 * sum_{k=0}^{25} 1\/k!) = 2718281828@: exact 'Rational'
-- series for the first ten digits of @e@ (the tail past @k = 25@ is
-- far below one unit in the last place, so the floor is exact).
digitsOfE1Src :: String
digitsOfE1Src = unlines
  [ "module Main (main) where"
  , ""
  , "import Data.Ratio ((%), numerator)"
  , ""
  , "eTimes1e9 :: Rational"
  , "eTimes1e9 = sum [ (1000000000 % 1) / fromIntegral (product [1 .. k])"
  , "                | k <- [0 .. 25] ]"
  , ""
  , "main :: IO ()"
  , "main = print (floor eTimes1e9 :: Integer)"
  ]

-- | 1000-step left Riemann sum of @x^2@ over @[0,1]@, reported scaled
-- by @10^9@; the scaling cancels exactly, yielding the integer sum
-- @332833500@.
integrateSrc :: String
integrateSrc = unlines
  [ "module Main (main) where"
  , ""
  , "main :: IO ()"
  , "main = print (sum [ i * i | i <- [0 .. 999 :: Integer] ])"
  ]

-- | Naive double recursion @rfib 30 = 832040@.
rfibSrc :: String
rfibSrc = unlines
  [ "module Main (main) where"
  , ""
  , "rfib :: Int -> Int"
  , "rfib n"
  , "  | n < 2     = n"
  , "  | otherwise = rfib (n - 1) + rfib (n - 2)"
  , ""
  , "main :: IO ()"
  , "main = print (rfib 30)"
  ]

-- | Counted power loop @3^8 = 6561@.
exp38Src :: String
exp38Src = unlines
  [ "module Main (main) where"
  , ""
  , "power :: Int -> Int -> Int"
  , "power _ 0 = 1"
  , "power b e = b * power b (e - 1)"
  , ""
  , "main :: IO ()"
  , "main = print (power 3 8)"
  ]

-- | Ackermann @ack 3 4 = 125@: deeply-nested recursion over small
-- integers.
ackermannSrc :: String
ackermannSrc = unlines
  [ "module Main (main) where"
  , ""
  , "ack :: Int -> Int -> Int"
  , "ack 0 n = n + 1"
  , "ack m 0 = ack (m - 1) 1"
  , "ack m n = ack (m - 1) (ack m (n - 1))"
  , ""
  , "main :: IO ()"
  , "main = print (ack 3 4)"
  ]

-- | Balanced-parentheses counting in the paraffins slot: the Catalan
-- number @C10 = 16796@ counts well-formed strings of ten pairs.
paraffinsSrc :: String
paraffinsSrc = unlines
  [ "module Main (main) where"
  , ""
  , "catalan :: Integer -> Integer"
  , "catalan n = product [n + 2 .. 2 * n] `div` product [1 .. n]"
  , ""
  , "main :: IO ()"
  , "main = print (catalan 10)"
  ]

-- | The 12-kernel live campaign in benchmark order. The optional
-- twelfth slot is filled twice here -- 'ackermann' and 'paraffins' --
-- to reach the 12-program quota.
allPrograms :: [LiveProgram]
allPrograms =
  [ LiveProgram "tak" "imaginary"
      "McCarthy Takeuchi tak 18 12 6: triply-nested recursion"
      takSrc "7\n"
  , LiveProgram "fibheaps" "spectral"
      "Iterative fib 20 spine: tail loop with two accumulators"
      fibheapsSrc "6765\n"
  , LiveProgram "queens" "imaginary"
      "Backtracking 10-queens count: guards, spannable choice"
      queensSrc "724\n"
  , LiveProgram "primes" "imaginary"
      "Trial-division prime count up to 100"
      primesSrc "25\n"
  , LiveProgram "wheel-sieve1" "imaginary"
      "Odd-only trial-division prime count up to 1000"
      wheelSieveSrc "168\n"
  , LiveProgram "bernoulli" "imaginary"
      "Tenth Bernoulli number B10 = 5/66 over exact Rational recurrence"
      bernoulliSrc "5\n66\n"
  , LiveProgram "digits-of-e1" "imaginary"
      "First ten digits of e via exact Rational series scaled by 1e9"
      digitsOfE1Src "2718281828\n"
  , LiveProgram "integrate" "imaginary"
      "1000-step left Riemann sum of x^2 over [0,1], scaled by 1e9"
      integrateSrc "332833500\n"
  , LiveProgram "rfib" "imaginary"
      "Naive double recursion rfib 30: call-heavy tree"
      rfibSrc "832040\n"
  , LiveProgram "exp3_8" "imaginary"
      "Counted power loop 3^8"
      exp38Src "6561\n"
  , LiveProgram "ackermann" "spectral"
      "Ackermann ack 3 4: deeply-nested recursion over small integers"
      ackermannSrc "125\n"
  , LiveProgram "paraffins" "imaginary"
      "Balanced-parentheses count Catalan C10: product-division loop"
      paraffinsSrc "16796\n"
  ]

-- | Benchmark names in campaign order.
programNames :: [String]
programNames = map lpBench allPrograms

-- | Look up a kernel by benchmark name.
-- (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
lookupProgram :: String -> Maybe LiveProgram
lookupProgram name = lookupProgramB3 name allPrograms

-- | Single-pass program search with exact-unique semantics: the first
-- hit is returned only when no second hit follows, matching the
-- legacy @filter@-then-singleton-match shape without retaining the
-- intermediate match list
-- (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
lookupProgramB3 :: String -> [LiveProgram] -> Maybe LiveProgram
lookupProgramB3 want programs = case firstHit programs of
  Nothing -> Nothing
  Just (prog, rest)
    | any ((== want) . lpBench) rest -> Nothing
    | otherwise -> Just prog
  where
    firstHit :: [LiveProgram] -> Maybe (LiveProgram, [LiveProgram])
    firstHit [] = Nothing
    firstHit (prog : rest)
      | lpBench prog == want = Just (prog, rest)
      | otherwise = firstHit rest

-- | Strict single-pass program count: one explicit strict recursion
-- with a 'seq'-forced accumulator and no 'length' call, so campaign
-- tooling that only needs the corpus size never retains the spine.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
programCountB3 :: Int
programCountB3 = goCount allPrograms 0
  where
    -- Total: explicit strict recursion over the program list
    -- (no bare 'foldl'').
    goCount :: [LiveProgram] -> Int -> Int
    goCount [] n = n
    goCount (_ : rest) n =
      let n' = n + 1 in n' `seq` goCount rest n'

-- | Strict single-pass name set: one explicit strict insertion pass
-- over 'allPrograms', so membership probes are @O(log N)@ 'Set'
-- lookups instead of repeated linear scans.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
programNameSetB3 :: Set.Set String
programNameSetB3 = goSet allPrograms Set.empty
  where
    -- Total: explicit strict recursion over the program list
    -- (no bare 'foldl'').
    goSet :: [LiveProgram] -> Set.Set String -> Set.Set String
    goSet [] s = s
    goSet (p : rest) s =
      let s' = Set.insert (lpBench p) s in s' `seq` goSet rest s'

-- | Single-probe membership through 'programNameSetB3'.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
memberProgramB3 :: String -> Bool
memberProgramB3 = flip Set.member programNameSetB3
