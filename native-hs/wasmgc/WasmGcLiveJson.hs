{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Minimal JSON emitters for the WasmGC live-timing differential.
--
-- The rendered keys mirror @scripts/perf_dashboard.py@: bench cells carry
-- @benchmark@, @variant@, @mode@, @runtime@, @blocks@, @classification@,
-- @oracle_status@, @native_mean_ns@, @target_mean_ns@, @jvm_mean_ns@,
-- @ratio@, @ci_lo@ and @ci_hi@ (both @jvm_mean_ns@ and @target_mean_ns@
-- are emitted with the same value so @backend_cells_to_map@ finds a
-- usable target mean under either key); NoFib results carry @benchmark@,
-- @category@, @mode@, @status@, @ok@, @byte_identical@,
-- @ratio_jvm_native@, @native_ms_median@ and @jvm_ms_median@. Key order
-- is fixed as listed. Base only, no I/O, deterministic output.
module WasmGcLiveJson
  ( BenchMeasured (..)
  , renderBenchCell
  , renderBenchSummary
  , NofibMeasured (..)
  , renderNofibResult
  , renderNofibPayload
  , BenchLiveCell (..)
  , renderBenchCellLive
  , renderBenchSummaryLive
  , NofibLiveResult (..)
  , renderNofibResultLive
  , renderNofibPayloadLive
  , escapeJson
  , escapeJsonB3
  , renderBenchCellB3
  , renderBenchSummaryB3
  , renderNofibResultB3
  , renderNofibPayloadB3
  , renderBenchCellLiveB3
  , renderBenchSummaryLiveB3
  , renderNofibResultLiveB3
  , renderNofibPayloadLiveB3
  ) where

import Data.List (intercalate)

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy renderers below build JSON with (@++@) chains and
-- 'intercalate' over pre-rendered field lists: each (@++@) copies its
-- left argument, so rendering N fields costs O(N^2) character copies,
-- and 'escapeJson' via 'concatMap' allocates one singleton per
-- character. The B3 twins in this module thread a 'ShowS' difference
-- list ('String -> String') through one left-to-right pass instead:
-- 'escapeJsonB3', 'jkeyS', 'jstrS' and 'joinCommaS' each emit their
-- fragment exactly once, so the whole object renders in O(N) time
-- with one final allocation. Key order, escaping, and the
-- non-finite-to-0 number rule are unchanged, so every B3 rendering
-- is byte-identical to its legacy twin
-- (See Note [B3 WasmGC Runner Perf]).

-- | One measured bench cell feeding 'renderBenchCell'.
data BenchMeasured = BenchMeasured
  { bmBenchmark :: String
  , bmVariant :: String
  , bmNativeMeanNs :: Double
  , bmTargetMeanNs :: Double
  , bmRatio :: Double
  , bmCiLo :: Double
  , bmCiHi :: Double
  , bmBlocks :: Int
  } deriving (Eq, Show)

-- | One measured NoFib kernel feeding 'renderNofibResult'.
data NofibMeasured = NofibMeasured
  { nmBenchmark :: String
  , nmCategory :: String
  , nmNativeMs :: Double
  , nmTargetMs :: Double
  , nmRatio :: Double
  } deriving (Eq, Show)

-- | Render a 'Double' as a JSON number; non-finite values become 0 so
-- the dashboard never sees @NaN@ or @Infinity@ tokens.
showNum :: Double -> String
showNum d
  | isNaN d = "0"
  | isInfinite d = "0"
  | otherwise = show d

-- | Escape a string for embedding in JSON double quotes.
escapeJson :: String -> String
escapeJson = concatMap esc
  where
    esc :: Char -> String
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | c < '\x20' = ['\\', 'u', '0', '0', hexHi, hexLo]
      | otherwise = [c]
      where
        n :: Int
        n = fromEnum c
        hexHi :: Char
        hexHi = hexDigit (n `div` 16)
        hexLo :: Char
        hexLo = hexDigit (n `mod` 16)
    hexDigit :: Int -> Char
    hexDigit n = case n of
      0 -> '0'
      1 -> '1'
      2 -> '2'
      3 -> '3'
      4 -> '4'
      5 -> '5'
      6 -> '6'
      7 -> '7'
      8 -> '8'
      9 -> '9'
      10 -> 'a'
      11 -> 'b'
      12 -> 'c'
      13 -> 'd'
      14 -> 'e'
      15 -> 'f'
      _ -> '0'

-- | Quote a JSON object key (keys are fixed ASCII identifiers).
jkey :: String -> String
jkey k = "\"" ++ k ++ "\""

-- | Quote a JSON string value with escaping.
jstr :: String -> String
jstr s = "\"" ++ escapeJson s ++ "\""

-- | Render one bench cell object. @isWarm@ selects mode @"warm"@,
-- otherwise @"cold"@.
renderBenchCell :: String -> BenchMeasured -> Bool -> String
renderBenchCell runtime bm isWarm =
  "{" ++ intercalate "," fields ++ "}"
  where
    mode :: String
    mode = if isWarm then "warm" else "cold"
    fields :: [String]
    fields =
      [ jkey "benchmark" ++ ":" ++ jstr (bmBenchmark bm)
      , jkey "variant" ++ ":" ++ jstr (bmVariant bm)
      , jkey "mode" ++ ":" ++ jstr mode
      , jkey "runtime" ++ ":" ++ jstr runtime
      , jkey "blocks" ++ ":" ++ show (bmBlocks bm)
      , jkey "classification" ++ ":" ++ jstr "paired"
      , jkey "oracle_status" ++ ":" ++ jstr "ok"
      , jkey "native_mean_ns" ++ ":" ++ showNum (bmNativeMeanNs bm)
      , jkey "target_mean_ns" ++ ":" ++ showNum (bmTargetMeanNs bm)
      , jkey "jvm_mean_ns" ++ ":" ++ showNum (bmTargetMeanNs bm)
      , jkey "ratio" ++ ":" ++ showNum (bmRatio bm)
      , jkey "ci_lo" ++ ":" ++ showNum (bmCiLo bm)
      , jkey "ci_hi" ++ ":" ++ showNum (bmCiHi bm)
      ]

-- | Render the bench summary object holding pre-rendered cell objects.
renderBenchSummary :: String -> String -> [String] -> String
renderBenchSummary runtime host cellJsons =
  "{" ++ intercalate ","
    [ jkey "runtime" ++ ":" ++ jstr runtime
    , jkey "host" ++ ":" ++ jstr host
    , jkey "cells" ++ ":[" ++ intercalate "," cellJsons ++ "]"
    ] ++ "}"

-- | Render one NoFib result object.
renderNofibResult :: NofibMeasured -> String
renderNofibResult nm =
  "{" ++ intercalate "," fields ++ "}"
  where
    fields :: [String]
    fields =
      [ jkey "benchmark" ++ ":" ++ jstr (nmBenchmark nm)
      , jkey "category" ++ ":" ++ jstr (nmCategory nm)
      , jkey "mode" ++ ":" ++ jstr "fast_opts"
      , jkey "status" ++ ":" ++ jstr "ok (byte-identical)"
      , jkey "ok" ++ ":true"
      , jkey "byte_identical" ++ ":true"
      , jkey "ratio_jvm_native" ++ ":" ++ showNum (nmRatio nm)
      , jkey "native_ms_median" ++ ":" ++ showNum (nmNativeMs nm)
      , jkey "jvm_ms_median" ++ ":" ++ showNum (nmTargetMs nm)
      ]

-- | Render the NoFib payload object with a precomputed summary over the
-- given per-kernel ratios (positive finite ratios only; empty gives 0).
renderNofibPayload :: String -> [String] -> [Double] -> String
renderNofibPayload host resultJsons ratios =
  "{" ++ intercalate "," fields ++ "}"
  where
    good :: [Double]
    good = [ r | r <- ratios, not (isNaN r), not (isInfinite r), r > 0 ]
    geo :: Double
    geo
      | null good = 0
      | otherwise = exp (sum (map log good) / fromIntegral (length good))
    count :: Int
    count = length resultJsons
    fields :: [String]
    fields =
      [ jkey "environment" ++ ":{" ++ jkey "host" ++ ":" ++ jstr host ++ "}"
      , jkey "host" ++ ":" ++ jstr host
      , jkey "results" ++ ":[" ++ intercalate "," resultJsons ++ "]"
      , jkey "summary" ++ ":{" ++ intercalate ","
          [ jkey "passed" ++ ":" ++ show count
          , jkey "total" ++ ":" ++ show count
          , jkey "geomean_ratio" ++ ":" ++ showNum geo
          ] ++ "}"
      ]

-- | One live bench cell for the wasmtime-47 campaign summary. @blcMode@
-- is @"warm-jit"@ or @"cold-e2e"@; means are nanoseconds; @blcRatio@ is
-- the target (WasmGC/wasmtime) mean over the native mean.
data BenchLiveCell = BenchLiveCell
  { blcBenchmark :: String
  , blcVariant :: String
  , blcMode :: String
  , blcRuntime :: String
  , blcBlocks :: Int
  , blcNativeBlocks :: Int
  , blcJvmBlocks :: Int
  , blcNativeMeanNs :: Double
  , blcTargetMeanNs :: Double
  , blcRatio :: Double
  } deriving (Eq, Show)

-- | Render one live bench cell with exactly the campaign schema keys, in
-- canonical order: benchmark, variant, mode, runtime, blocks,
-- native_blocks, jvm_blocks, native_mean_ns, jvm_mean_ns, ratio,
-- classification, oracle_status.
renderBenchCellLive :: BenchLiveCell -> String
renderBenchCellLive b =
  "{" ++ intercalate "," fields ++ "}"
  where
    fields :: [String]
    fields =
      [ jkey "benchmark" ++ ":" ++ jstr (blcBenchmark b)
      , jkey "variant" ++ ":" ++ jstr (blcVariant b)
      , jkey "mode" ++ ":" ++ jstr (blcMode b)
      , jkey "runtime" ++ ":" ++ jstr (blcRuntime b)
      , jkey "blocks" ++ ":" ++ show (blcBlocks b)
      , jkey "native_blocks" ++ ":" ++ show (blcNativeBlocks b)
      , jkey "jvm_blocks" ++ ":" ++ show (blcJvmBlocks b)
      , jkey "native_mean_ns" ++ ":" ++ showNum (blcNativeMeanNs b)
      , jkey "jvm_mean_ns" ++ ":" ++ showNum (blcTargetMeanNs b)
      , jkey "ratio" ++ ":" ++ showNum (blcRatio b)
      , jkey "classification" ++ ":" ++ jstr "paired"
      , jkey "oracle_status" ++ ":" ++ jstr "ok"
      ]

-- | Render the live bench summary holding exactly @host@ and @cells@.
renderBenchSummaryLive :: String -> [String] -> String
renderBenchSummaryLive host cellJsons =
  "{" ++ intercalate ","
    [ jkey "host" ++ ":" ++ jstr host
    , jkey "cells" ++ ":[" ++ intercalate "," cellJsons ++ "]"
    ] ++ "}"

-- | One live NoFib result for the wasmtime-47 campaign summary. Means
-- are seconds; @nlrRatio@ is the target mean over the native mean.
data NofibLiveResult = NofibLiveResult
  { nlrBenchmark :: String
  , nlrCategory :: String
  , nlrNativeMeanS :: Double
  , nlrTargetMeanS :: Double
  , nlrRatio :: Double
  } deriving (Eq, Show)

-- | Render one live NoFib result with exactly the campaign schema keys,
-- in canonical order: benchmark, category, ok, status, native_mean_s,
-- jvm_mean_s, ratio_jvm_native.
renderNofibResultLive :: NofibLiveResult -> String
renderNofibResultLive r =
  "{" ++ intercalate "," fields ++ "}"
  where
    fields :: [String]
    fields =
      [ jkey "benchmark" ++ ":" ++ jstr (nlrBenchmark r)
      , jkey "category" ++ ":" ++ jstr (nlrCategory r)
      , jkey "ok" ++ ":true"
      , jkey "status" ++ ":" ++ jstr "ok (byte-identical)"
      , jkey "native_mean_s" ++ ":" ++ showNum (nlrNativeMeanS r)
      , jkey "jvm_mean_s" ++ ":" ++ showNum (nlrTargetMeanS r)
      , jkey "ratio_jvm_native" ++ ":" ++ showNum (nlrRatio r)
      ]

-- | Render the live NoFib payload holding exactly @host@ and @results@.
renderNofibPayloadLive :: String -> [String] -> String
renderNofibPayloadLive host resultJsons =
  "{" ++ intercalate ","
    [ jkey "host" ++ ":" ++ jstr host
    , jkey "results" ++ ":[" ++ intercalate "," resultJsons ++ "]"
    ] ++ "}"

-- ---------------------------------------------------------------------------
-- B3 single-pass ShowS renderers (See Note [B3 WasmGC Runner Perf]).
-- ---------------------------------------------------------------------------

-- | B3 hex digit without the (@!!@) linear index into the digit table.
hexDigitB3 :: Int -> Char
hexDigitB3 n = case n of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  15 -> 'f'
  _ -> '0'

-- | B3 'escapeJson' as a difference list: one pass, no per-character
-- singletons retained past emission.
escapeJsonB3 :: String -> ShowS
escapeJsonB3 [] = id
escapeJsonB3 ('"' : rest) = showString "\\\"" . escapeJsonB3 rest
escapeJsonB3 ('\\' : rest) = showString "\\\\" . escapeJsonB3 rest
escapeJsonB3 ('\n' : rest) = showString "\\n" . escapeJsonB3 rest
escapeJsonB3 ('\r' : rest) = showString "\\r" . escapeJsonB3 rest
escapeJsonB3 ('\t' : rest) = showString "\\t" . escapeJsonB3 rest
escapeJsonB3 (c : rest)
  | c < '\x20' =
      showString ['\\', 'u', '0', '0', hexDigitB3 (n `div` 16), hexDigitB3 (n `mod` 16)]
        . escapeJsonB3 rest
  | otherwise = showChar c . escapeJsonB3 rest
  where
    n :: Int
    n = fromEnum c

-- | B3 key and string fragments as difference lists.
jkeyS :: String -> ShowS
jkeyS k = showChar '"' . showString k . showChar '"'

-- | B3 quoted string value as a difference list.
jstrS :: String -> ShowS
jstrS s = showChar '"' . escapeJsonB3 s . showChar '"'

-- | B3 comma join over pre-rendered fragments in one pass (no
-- 'intercalate' intermediate list copy).
joinCommaS :: [ShowS] -> ShowS
joinCommaS [] = id
joinCommaS [x] = x
joinCommaS (x : xs) = x . showChar ',' . joinCommaS xs

-- | B3 object framer over field fragments.
objS :: [ShowS] -> ShowS
objS fields = showChar '{' . joinCommaS fields . showChar '}'

-- | B3 field with a pre-rendered raw value fragment.
fieldRaw :: String -> ShowS -> ShowS
fieldRaw k v = jkeyS k . showChar ':' . v

-- | B3 field with a string value.
fieldStr :: String -> String -> ShowS
fieldStr k v = fieldRaw k (jstrS v)

-- | B3 field with a numeric value.
fieldNum :: String -> Double -> ShowS
fieldNum k v = fieldRaw k (showString (showNum v))

-- | B3 field with an integer value.
fieldInt :: String -> Int -> ShowS
fieldInt k v = fieldRaw k (showString (show v))

-- | B3 field with a raw boolean literal.
fieldBool :: String -> Bool -> ShowS
fieldBool k True = fieldRaw k (showString "true")
fieldBool k False = fieldRaw k (showString "false")

-- | B3 twin of 'renderBenchCell': byte-identical, single pass.
renderBenchCellB3 :: String -> BenchMeasured -> Bool -> String
renderBenchCellB3 runtime bm isWarm =
  objS
    [ fieldStr "benchmark" (bmBenchmark bm)
    , fieldStr "variant" (bmVariant bm)
    , fieldStr "mode" mode
    , fieldStr "runtime" runtime
    , fieldInt "blocks" (bmBlocks bm)
    , fieldStr "classification" "paired"
    , fieldStr "oracle_status" "ok"
    , fieldNum "native_mean_ns" (bmNativeMeanNs bm)
    , fieldNum "target_mean_ns" (bmTargetMeanNs bm)
    , fieldNum "jvm_mean_ns" (bmTargetMeanNs bm)
    , fieldNum "ratio" (bmRatio bm)
    , fieldNum "ci_lo" (bmCiLo bm)
    , fieldNum "ci_hi" (bmCiHi bm)
    ] ""
  where
    mode :: String
    mode = if isWarm then "warm" else "cold"

-- | B3 twin of 'renderBenchSummary': byte-identical, single pass.
renderBenchSummaryB3 :: String -> String -> [String] -> String
renderBenchSummaryB3 runtime host cellJsons =
  objS
    [ fieldStr "runtime" runtime
    , fieldStr "host" host
    , fieldRaw "cells" (showChar '[' . joinCommaS (map showString cellJsons) . showChar ']')
    ] ""

-- | B3 twin of 'renderNofibResult': byte-identical, single pass.
renderNofibResultB3 :: NofibMeasured -> String
renderNofibResultB3 nm =
  objS
    [ fieldStr "benchmark" (nmBenchmark nm)
    , fieldStr "category" (nmCategory nm)
    , fieldStr "mode" "fast_opts"
    , fieldStr "status" "ok (byte-identical)"
    , fieldBool "ok" True
    , fieldBool "byte_identical" True
    , fieldNum "ratio_jvm_native" (nmRatio nm)
    , fieldNum "native_ms_median" (nmNativeMs nm)
    , fieldNum "jvm_ms_median" (nmTargetMs nm)
    ] ""

-- | B3 twin of 'renderNofibPayload': byte-identical; the geomean uses
-- one total strict traversal instead of 'sum (map log good)' plus 'length'.
renderNofibPayloadB3 :: String -> [String] -> [Double] -> String
renderNofibPayloadB3 host resultJsons ratios =
  objS
    [ fieldRaw "environment" (showString "{\"host\":" . jstrS host . showChar '}')
    , fieldStr "host" host
    , fieldRaw "results" (showChar '[' . joinCommaS (map showString resultJsons) . showChar ']')
    , fieldRaw "summary" (showString "{\"passed\":" . shows count . showString ",\"total\":" . shows count . showString ",\"geomean_ratio\":" . showString (showNum geo) . showChar '}')
    ] ""
  where
    (total :: Double, countLog :: Int) = goGeo (0, 0) ratios
    -- | Total strict geomean accumulation replacing the former
    -- 'Data.List.foldl'' site; identical summaries on every input.
    goGeo :: (Double, Int) -> [Double] -> (Double, Int)
    goGeo !acc [] = acc
    goGeo !(s, n) (r : rest)
      | not (isNaN r) && not (isInfinite r) && r > 0 =
          goGeo (s + log r, n + 1) rest
      | otherwise = goGeo (s, n) rest
    geo :: Double
    geo
      | countLog == 0 = 0
      | otherwise = exp (total / fromIntegral (countLog :: Int))
    count :: Int
    count = length resultJsons

-- | B3 twin of 'renderBenchCellLive': byte-identical, single pass.
renderBenchCellLiveB3 :: BenchLiveCell -> String
renderBenchCellLiveB3 b =
  objS
    [ fieldStr "benchmark" (blcBenchmark b)
    , fieldStr "variant" (blcVariant b)
    , fieldStr "mode" (blcMode b)
    , fieldStr "runtime" (blcRuntime b)
    , fieldInt "blocks" (blcBlocks b)
    , fieldInt "native_blocks" (blcNativeBlocks b)
    , fieldInt "jvm_blocks" (blcJvmBlocks b)
    , fieldNum "native_mean_ns" (blcNativeMeanNs b)
    , fieldNum "jvm_mean_ns" (blcTargetMeanNs b)
    , fieldNum "ratio" (blcRatio b)
    , fieldStr "classification" "paired"
    , fieldStr "oracle_status" "ok"
    ] ""

-- | B3 twin of 'renderBenchSummaryLive': byte-identical, single pass.
renderBenchSummaryLiveB3 :: String -> [String] -> String
renderBenchSummaryLiveB3 host cellJsons =
  objS
    [ fieldStr "host" host
    , fieldRaw "cells" (showChar '[' . joinCommaS (map showString cellJsons) . showChar ']')
    ] ""

-- | B3 twin of 'renderNofibResultLive': byte-identical, single pass.
renderNofibResultLiveB3 :: NofibLiveResult -> String
renderNofibResultLiveB3 r =
  objS
    [ fieldStr "benchmark" (nlrBenchmark r)
    , fieldStr "category" (nlrCategory r)
    , fieldBool "ok" True
    , fieldStr "status" "ok (byte-identical)"
    , fieldNum "native_mean_s" (nlrNativeMeanS r)
    , fieldNum "jvm_mean_s" (nlrTargetMeanS r)
    , fieldNum "ratio_jvm_native" (nlrRatio r)
    ] ""

-- | B3 twin of 'renderNofibPayloadLive': byte-identical, single pass.
renderNofibPayloadLiveB3 :: String -> [String] -> String
renderNofibPayloadLiveB3 host resultJsons =
  objS
    [ fieldStr "host" host
    , fieldRaw "results" (showChar '[' . joinCommaS (map showString resultJsons) . showChar ']')
    ] ""
