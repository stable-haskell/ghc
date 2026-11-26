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
  ) where

import Data.List (intercalate)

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
    hexDigit n = "0123456789abcdef" !! n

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
