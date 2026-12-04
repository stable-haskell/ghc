-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure campaign logic shared by the live CoreCLR 10 runner
-- ('ClrLiveMain') and its assertion suite ('ClrLiveCheck').
--
-- Every benchmark cell is a genuine 'RealKernel' ('tier1Kernels' ++
-- 'tier2Kernels' ++ 'tier2bKernels' ++ 'tier3Kernels' ++ 'tier4Kernels',
-- 39 cells) and every NoFib program a
-- genuine 'RealKernel' ('nofibKernels', 12 programs). Each kernel's CIL
-- assembly (via 'mkTimedAssembly') prints the exact oracle stdout
-- lines, then @---TIMING---@, then the accumulation of the 5 timed
-- @Run()@ results, then 5 per-iteration in-process monotonic
-- nanosecond lines (5 untimed warmup iterations precede the timed
-- ones); the genuine Haskell oracle ('rkNativeSource') implements the
-- identical protocol with @GHC.Clock.getMonotonicTimeNSec@, @evaluate@,
-- and an accumulator-threaded timed loop.
--
-- Measurement protocol per kernel and side (@--single@, warm-jit,
-- cold-e2e):
--
-- * @--single@: evaluate once, print exactly the oracle stdout lines.
--   The live runner diffs native @ghc -O2 --single@ stdout against
--   @dotnet --single@ stdout and against the corpus expectation,
--   byte-for-byte.
-- * warm-jit: the 5 timed in-process per-iteration nanosecond lines of
--   a full run (both sides use in-process monotonic clocks).
-- * cold-e2e: fresh-process end-to-end wall nanoseconds of a full run.
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveRunner
  ( -- * Genuine kernel lists
    benchKernels
  , benchKernelIds
    -- * Timed-output protocol
  , parseTimedOutput
  , checkKernelOracle
  , itersPerRun
    -- * Timing statistics
  , meanNs
  , ratioOf
  , classifyRatio
  , meanNsChecked
  , ratioChecked
  , validateBenchCell
    -- * Campaign block counts
  , warmBlocks
  , coldBlocks
    -- * Minimal JSON
  , Json (..)
  , renderJson
  , jsonEscape
    -- * Summary builders
  , BenchCellOut (..)
  , benchCellJson
  , renderBenchSummary
  , NofibOut (..)
  , nofibOkStatus
  , nofibResultJson
  , renderNofibSummary
  ) where

import ClrLiveKernelCommon (RealKernel (..), timingDelimiter)
import ClrLiveKernelsTier1 (tier1Kernels)
import ClrLiveKernelsTier2 (tier2Kernels)
import ClrLiveKernelsTier2b (tier2bKernels)
import ClrLiveKernelsTier3 (tier3Kernels)
import ClrLiveKernelsTier4 (tier4Kernels)
import Data.Char (ord)
import Data.List (intercalate)

-- ------------------------------------------------------------ kernel lists

-- | The 39 genuine benchmark kernels: 10 tier-1, 10 tier-2, 3 tier-2b,
-- 12 tier-3, 4 tier-4.
benchKernels :: [RealKernel]
benchKernels =
  tier1Kernels ++ tier2Kernels ++ tier2bKernels ++ tier3Kernels ++ tier4Kernels

-- | @(benchmark, variant)@ ids of every bench kernel.
benchKernelIds :: [(String, String)]
benchKernelIds = [(rkBenchmark k, rkVariant k) | k <- benchKernels]

-- ------------------------------------------------------------ timed-output protocol

-- | Timed iterations per full run (fixed by 'mkTimedAssembly' and the
-- native oracle harness alike: 5 warmup, 5 timed).
itersPerRun :: Int
itersPerRun = 5

-- | Split a full-run stdout into oracle lines, the accumulation line,
-- and the per-iteration nanosecond lines. The delimiter must be
-- present with at least an accumulation line and one timing line after
-- it; only pre-delimiter lines are oracle.
parseTimedOutput :: String -> Either String ([String], Integer, [Integer])
parseTimedOutput out = case break (== timingDelimiter) (lines out) of
  (oracle, _ : accLine : dtLines) -> do
    acc <- parseInt "acc" accLine
    dts <- mapM (parseInt "dt") dtLines
    case dts of
      [] -> Left "ClrLiveRunner: no timing lines after ---TIMING---"
      _ -> Right (oracle, acc, dts)
  _ -> Left "ClrLiveRunner: expected oracle lines, ---TIMING---, acc, timings"
  where
    parseInt :: String -> String -> Either String Integer
    parseInt what s = case reads s of
      [(n, "")] -> Right n
      _ -> Left ("ClrLiveRunner: non-integer " ++ what ++ ": " ++ show s)

-- | Check pre-delimiter oracle lines against the kernel's exact
-- expected stdout, byte-for-byte.
checkKernelOracle :: RealKernel -> [String] -> Either String ()
checkKernelOracle kernel oracleLines
  | unlines oracleLines == rkExpectedStdout kernel = Right ()
  | otherwise = Left
      ("ClrLiveRunner: oracle mismatch for "
        ++ rkBenchmark kernel ++ ":" ++ rkVariant kernel
        ++ ": got " ++ show oracleLines
        ++ ", want " ++ show (rkExpectedStdout kernel))

-- ------------------------------------------------------------ timing statistics

-- | Campaign block allocation: 5 warm-jit blocks (fresh full runs
-- whose pooled in-process iterations feed the warm means) plus 5
-- cold-e2e blocks (fresh-process end-to-end walls) per kernel and
-- side. Both satisfy the dashboard @blocks >= 2@ pairing gate.
warmBlocks :: Int
warmBlocks = 5

-- | Cold blocks per kernel and side; see 'warmBlocks'.
coldBlocks :: Int
coldBlocks = 5

-- | Arithmetic mean of per-block nanoseconds (caller guarantees
-- non-empty, finite, positive inputs).
meanNs :: [Double] -> Double
meanNs xs = sum xs / fromIntegral (length xs)

-- | Target-over-native ratio (both means strictly positive).
ratioOf :: Double -> Double -> Double
ratioOf native target = target / native

-- | Compare verdict for paired cells: strictly faster than 0.9x is an
-- improvement, strictly slower than 1.1x a regression, anything
-- between is inconclusive. Never emits a @_is_bad_classification@
-- token (@unresolved@\/@failed@\/@blocked:*@), so paired cells always
-- enter the dashboard pairing.
classifyRatio :: Double -> String
classifyRatio r
  | r < 0.9 = "improvement"
  | r > 1.1 = "regression"
  | otherwise = "inconclusive"

-- | Checked arithmetic mean: refuses empty, non-finite, or negative
-- timing samples fail-closed (a NaN mean would silently poison every
-- downstream dashboard cell).
meanNsChecked :: [Double] -> Either String Double
meanNsChecked [] = Left "ClrLiveRunner: empty timing sample"
meanNsChecked xs
  | any isNaN xs = Left "ClrLiveRunner: NaN timing sample"
  | any isInfinite xs = Left "ClrLiveRunner: infinite timing sample"
  | any (< 0) xs = Left "ClrLiveRunner: negative timing sample"
  | otherwise = Right (meanNs xs)

-- | Checked target-over-native ratio: both means must be finite, the
-- native mean strictly positive and the target mean non-negative,
-- else the ratio is physically meaningless.
ratioChecked :: Double -> Double -> Either String Double
ratioChecked native target
  | isNaN native || isNaN target = Left "ClrLiveRunner: NaN ratio input"
  | isInfinite native || isInfinite target =
      Left "ClrLiveRunner: infinite ratio input"
  | native <= 0 = Left "ClrLiveRunner: non-positive native mean"
  | target < 0 = Left "ClrLiveRunner: negative target mean"
  | otherwise = Right (ratioOf native target)

-- | Validate a dashboard cell fail-closed: a positive block count, a
-- non-empty oracle status, finite means with a strictly positive
-- native side, a stored ratio matching the recomputed ratio within
-- @1e-9@ relative tolerance, and a stored classification matching
-- 'classifyRatio' on the stored ratio.
validateBenchCell :: BenchCellOut -> Either String BenchCellOut
validateBenchCell c
  | bcoBlocks c <= 0 = Left (tag ++ ": non-positive blocks")
  | null (bcoOracleStatus c) = Left (tag ++ ": empty oracle status")
  | otherwise = do
      ratio <- ratioChecked (bcoNativeNs c) (bcoTargetNs c)
      checkConsistent ratio
  where
    tag = "ClrLiveRunner cell " ++ bcoBenchmark c ++ ":" ++ bcoVariant c
    checkConsistent ratio
      | abs (ratio - bcoRatio c) > 1e-9 * max 1 (abs ratio) =
          Left (tag ++ ": ratio mismatch: recomputed " ++ show ratio
            ++ ", stored " ++ show (bcoRatio c))
      | classifyRatio (bcoRatio c) /= bcoClassification c =
          Left (tag ++ ": classification mismatch: "
            ++ show (bcoClassification c) ++ " for ratio "
            ++ show (bcoRatio c))
      | otherwise = Right c

-- ------------------------------------------------------------ minimal JSON

-- | Tiny JSON value (string escaping per RFC 8259 for @\"@, @\\@ and
-- control characters; anything below 0x20 not in the short-escape
-- table renders as @\\u00XX@).
data Json
  = JStr String
  | JNum Double
  | JInt Integer
  | JBool Bool
  | JNull
  | JArr [Json]
  | JObj [(String, Json)]
  deriving (Eq, Show)

-- | Escape a string body (without the surrounding quotes).
jsonEscape :: String -> String
jsonEscape = concatMap esc
  where
    esc :: Char -> String
    esc c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      '\b' -> "\\b"
      '\f' -> "\\f"
      _ | ord c < 0x20 -> "\\u00" ++ hex (ord c `div` 16) ++ hex (ord c `mod` 16)
        | otherwise -> [c]
    hex :: Int -> String
    hex n = [hexDigit n]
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
      _ -> 'x'

-- | Render a 'Json' value compactly. Non-finite 'JNum' renders as
-- @null@ (never @NaN@\/@Infinity@, which are not JSON).
renderJson :: Json -> String
renderJson val = case val of
  JStr s -> "\"" ++ jsonEscape s ++ "\""
  JNum d
    | isNaN d || isInfinite d -> "null"
    | otherwise -> show d
  JInt n -> show n
  JBool True -> "true"
  JBool False -> "false"
  JNull -> "null"
  JArr xs -> "[" ++ intercalate "," (map renderJson xs) ++ "]"
  JObj kvs ->
    "{" ++ intercalate "," (map renderPair kvs) ++ "}"
    where
      renderPair (k, v) = "\"" ++ jsonEscape k ++ "\":" ++ renderJson v

-- ------------------------------------------------------------ summary builders

-- | One measured dashboard cell (one mode of one benchmark cell).
data BenchCellOut = BenchCellOut
  { bcoBenchmark :: String
  , bcoVariant :: String
  , bcoWarm :: Bool
  , bcoBlocks :: Int
  , bcoNativeNs :: Double
  , bcoTargetNs :: Double
  , bcoRatio :: Double
  , bcoClassification :: String
  , bcoOracleStatus :: String
  , bcoExtra :: [(String, Json)]
  } deriving (Eq, Show)

-- | Dashboard cell object. @mode@ is @warm-jit@ (kind @warm@) or
-- @cold-e2e@ (kind @cold@); @runtime@ is @clr_net10@; means key under
-- the JVM\/CLR harness @jvm_mean_ns@ naming accepted by
-- @backend_cells_to_map@.
benchCellJson :: BenchCellOut -> Json
benchCellJson c = JObj
  ( [ ("benchmark", JStr (bcoBenchmark c))
    , ("variant", JStr (bcoVariant c))
    , ("mode", JStr (if bcoWarm c then "warm-jit" else "cold-e2e"))
    , ("runtime", JStr "clr_net10")
    , ("blocks", JInt (fromIntegral (bcoBlocks c)))
    , ("native_mean_ns", JNum (bcoNativeNs c))
    , ("jvm_mean_ns", JNum (bcoTargetNs c))
    , ("ratio", JNum (bcoRatio c))
    , ("classification", JStr (bcoClassification c))
    , ("oracle_status", JStr (bcoOracleStatus c))
    ] ++ bcoExtra c
  )

-- | Render @docs\/reports\/clr-net10-bench-summary.json@: @{"cells":
-- [...], "environment": {"host": ...}, ...}@.
renderBenchSummary :: String -> String -> String -> [BenchCellOut] -> String
renderBenchSummary host dotnetVersion timestamp cells =
  renderJson (JObj
    [ ("cells", JArr (map benchCellJson cells))
    , ("environment", JObj
        [ ("host", JStr host)
        ])
    , ("runtime", JStr "clr_net10")
    , ("host", JStr host)
    , ("dotnet", JStr dotnetVersion)
    , ("timestamp", JStr timestamp)
    , ("method", JStr
        ( "Genuine-kernel campaign: each cell is a real CIL kernel plus "
          ++ "a genuine Haskell oracle with the identical timed protocol "
          ++ "(oracle lines, ---TIMING---, acc, 5 in-process monotonic ns "
          ++ "lines after 5 warmup iterations). warm-jit means pool the "
          ++ "in-process per-iteration nanoseconds (Stopwatch ticks on CLR, "
          ++ "GHC.Clock.getMonotonicTimeNSec natively); cold-e2e means are "
          ++ "fresh-process end-to-end wall nanoseconds (5 warm-jit plus 5 "
          ++ "cold-e2e blocks per cell and side); every oracle section is "
          ++ "diffed against the corpus kernel_expected_stdout "
          ++ "byte-for-byte."
        ))
    ]) ++ "\n"

-- | The NoFib pass status: every result that enters the summary ran
-- byte-identical (native kernel oracle stdout equals the corpus
-- expectation /and/ the CLR kernel oracle stdout equals the same
-- expectation).
nofibOkStatus :: String
nofibOkStatus = "ok (byte-identical)"

-- | One NoFib result row.
data NofibOut = NofibOut
  { noBenchmark :: String
  , noCategory :: String
  , noOk :: Bool
  , noRatio :: Double
  , noExtra :: [(String, Json)]
  } deriving (Eq, Show)

-- | Dashboard NoFib result object (@ratio_jvm_native@ is the
-- CLR-over-native cold-e2e wall-time ratio; kernel stdout oracle
-- fields ride in @noExtra@).
nofibResultJson :: NofibOut -> Json
nofibResultJson r = JObj
  ( [ ("benchmark", JStr (noBenchmark r))
    , ("category", JStr (noCategory r))
    , ("ok", JBool (noOk r))
    , ("status", JStr nofibOkStatus)
    , ("ratio_jvm_native", JNum (noRatio r))
    ] ++ noExtra r
  )

-- | Render @docs\/reports\/clr-net10-nofib-summary.json@:
-- @{"results": [...], "environment": {"host": ...}}@.
renderNofibSummary :: String -> String -> String -> [NofibOut] -> String
renderNofibSummary host dotnetVersion timestamp results =
  renderJson (JObj
    [ ("results", JArr (map nofibResultJson results))
    , ("environment", JObj
        [ ("host", JStr host)
        ])
    , ("host", JStr host)
    , ("status", JStr nofibOkStatus)
    , ("runtime", JStr "clr_net10")
    , ("dotnet", JStr dotnetVersion)
    , ("timestamp", JStr timestamp)
    , ("vehicle", JStr
        ( "Per-kernel genuine CIL program (dotnet oracle section vs "
          ++ "corpus expectation, byte-identical) plus the genuine "
          ++ "Haskell oracle compiled with ghc -O2 (--single stdout vs "
          ++ "corpus expectation, byte-identical); cold-e2e walls give "
          ++ "ratio_jvm_native."
        ))
    ]) ++ "\n"
