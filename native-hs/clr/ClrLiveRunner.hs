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
--
-- Note [Tier9 B3 Runner Linearization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-9 slice linearizes the runner's emission and statistics
-- passes behind the exact legacy shapes (INV-QUAL-006: no
-- benchmark-name special-casing anywhere):
--
-- * 'meanNsB9': one strict left-to-right pass accumulating the total
--   and the count (the legacy 'sum' plus 'length' traversed the
--   sample twice); 'meanNs' delegates to it with identical values,
--   including the empty-sample @NaN@;
-- * 'jsonEscapeB9' \/ 'renderJsonB9': 'ShowS' difference-list
--   rendering (the legacy per-character and separator copies were
--   quadratic on large summaries); 'jsonEscape' and 'renderJson'
--   delegate with byte-identical output, including the
--   @\\u00XX@ control escapes and non-finite @null@;
-- * 'eqUnlinesB9': allocation-free oracle comparison (the legacy
--   'unlines' rebuilt the whole oracle text to compare it);
--   'checkKernelOracle' delegates with the identical verdict and the
--   identical mismatch message.
module ClrLiveRunner
  ( -- * Genuine kernel lists
    benchKernels
  , benchKernelIds
    -- * Timed-output protocol
  , parseTimedOutput
  , checkKernelOracle
  , eqUnlinesB9
  , itersPerRun
    -- * Timing statistics
  , meanNs
  , meanNsB9
  , checkSamplesB3
  , countIfB3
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
  , renderJsonB9
  , jsonEscape
  , jsonEscapeB9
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
import Data.Char (intToDigit, ord)
import Data.List (stripPrefix)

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
-- (see Note [Tier9 B3 Runner Linearization]).
checkKernelOracle :: RealKernel -> [String] -> Either String ()
checkKernelOracle kernel oracleLines
  | eqUnlinesB9 oracleLines (rkExpectedStdout kernel) = Right ()
  | otherwise = Left
      ("ClrLiveRunner: oracle mismatch for "
        ++ rkBenchmark kernel ++ ":" ++ rkVariant kernel
        ++ ": got " ++ show oracleLines
        ++ ", want " ++ show (rkExpectedStdout kernel))

-- | True exactly when @unlines ls == s@, decided line by line with
-- 'stripPrefix' (no rebuilt oracle text, no per-line length
-- traversals). Every line must match verbatim and be followed by its
-- @\\n@ terminator; embedded newlines inside a line match through
-- the same prefix walk 'unlines' would emit.
-- (see Note [Tier9 B3 Runner Linearization]).
eqUnlinesB9 :: [String] -> String -> Bool
eqUnlinesB9 [] s = null s
eqUnlinesB9 (l : ls) s = case stripPrefix l s of
  Just ('\n' : rest) -> eqUnlinesB9 ls rest
  Just _ -> False
  Nothing -> False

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
-- (see Note [Tier9 B3 Runner Linearization]).
meanNs :: [Double] -> Double
meanNs = meanNsB9

-- | Single strict left-to-right mean: one pass accumulates the total
-- and the count (the legacy 'sum' plus 'length' traversed the sample
-- twice). Addition order is unchanged, so every finite sample means
-- exactly what it did; the empty sample still divides @0\/0@ to
-- @NaN@.
-- (see Note [Tier9 B3 Runner Linearization]).
meanNsB9 :: [Double] -> Double
meanNsB9 xs = go 0 0 xs
  where
    go :: Double -> Int -> [Double] -> Double
    go total count [] = total / fromIntegral count
    go total count (y : ys) =
      let total' = total + y
          count' = count + 1
      in total' `seq` count' `seq` go total' count' ys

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
-- (see Note [B3 CLR Runner Perf]).
meanNsChecked :: [Double] -> Either String Double
meanNsChecked [] = Left "ClrLiveRunner: empty timing sample"
meanNsChecked xs = case checkSamplesB3 xs of
  Left why -> Left why
  Right () -> Right (meanNs xs)

-- | Single-pass sample validation: one strict left-to-right walk
-- records the NaN\/infinite\/negative flags, replacing the three
-- full 'any' traversals while keeping their error priority (NaN
-- first, then infinite, then negative)
-- (see Note [B3 CLR Runner Perf]).
checkSamplesB3 :: [Double] -> Either String ()
checkSamplesB3 xs
  | hasNaN = Left "ClrLiveRunner: NaN timing sample"
  | hasInf = Left "ClrLiveRunner: infinite timing sample"
  | hasNeg = Left "ClrLiveRunner: negative timing sample"
  | otherwise = Right ()
  where
    (hasNaN, hasInf, hasNeg) = goWalk xs False False False
    -- Total: explicit strict recursion over the sample
    -- (no bare 'foldl'').
    goWalk :: [Double] -> Bool -> Bool -> Bool -> (Bool, Bool, Bool)
    goWalk [] sawNaN sawInf sawNeg = (sawNaN, sawInf, sawNeg)
    goWalk (x : rest) sawNaN sawInf sawNeg =
      let sawNaN' = sawNaN || isNaN x
          sawInf' = sawInf || isInfinite x
          sawNeg' = sawNeg || x < 0
      in sawNaN' `seq` sawInf' `seq` sawNeg' `seq` goWalk rest sawNaN' sawInf' sawNeg'

-- | Strict single-pass satisfying-element census behind the exact
-- legacy @length . filter@ shape: one walk replaces the filter
-- build plus the length traversal
-- (see Note [B3 CLR Runner Perf]).
countIfB3 :: (a -> Bool) -> [a] -> Int
countIfB3 keep xs = goCount xs 0
  where
    -- Total: explicit strict recursion over the list (no bare
    -- 'foldl''). No local signature: the helper shares the outer
    -- element type instead of shadowing it with a fresh variable.
    goCount [] acc = acc
    goCount (x : rest) acc =
      let acc' = if keep x then acc + 1 else acc
      in acc' `seq` goCount rest acc'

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
-- (see Note [Tier9 B3 Runner Linearization]).
jsonEscape :: String -> String
jsonEscape s = jsonEscapeB9 s ""

-- | Difference-list escape: one left-to-right pass, no per-character
-- intermediate strings. Control characters below @0x20@ outside the
-- short-escape table render as @\\u00XX@ with lowercase hex digits,
-- exactly as before ('intToDigit' agrees with the legacy digit table
-- on the @0..15@ domain; larger inputs never occur here).
-- (see Note [Tier9 B3 Runner Linearization]).
jsonEscapeB9 :: String -> ShowS
jsonEscapeB9 [] = id
jsonEscapeB9 (c : cs) = escS c . jsonEscapeB9 cs
  where
    escS :: Char -> ShowS
    escS '"' = showString "\\\""
    escS '\\' = showString "\\\\"
    escS '\n' = showString "\\n"
    escS '\r' = showString "\\r"
    escS '\t' = showString "\\t"
    escS '\b' = showString "\\b"
    escS '\f' = showString "\\f"
    escS ch
      | ord ch < 0x20 =
          showString "\\u00"
            . showChar (intToDigit (ord ch `div` 16))
            . showChar (intToDigit (ord ch `mod` 16))
      | otherwise = showChar ch

-- | Render a 'Json' value compactly. Non-finite 'JNum' renders as
-- @null@ (never @NaN@\/@Infinity@, which are not JSON).
-- (see Note [Tier9 B3 Runner Linearization]).
renderJson :: Json -> String
renderJson val = renderJsonB9 val ""

-- | Difference-list rendering: separators compose directly, so
-- large cell summaries render in one linear pass with byte-identical
-- output.
-- (see Note [Tier9 B3 Runner Linearization]).
renderJsonB9 :: Json -> ShowS
renderJsonB9 val = case val of
  JStr s -> showChar '"' . jsonEscapeB9 s . showChar '"'
  JNum d
    | isNaN d || isInfinite d -> showString "null"
    | otherwise -> showString (show d)
  JInt n -> showString (show n)
  JBool True -> showString "true"
  JBool False -> showString "false"
  JNull -> showString "null"
  JArr xs -> showChar '[' . renderSeqB9 (map renderJsonB9 xs) . showChar ']'
  JObj kvs -> showChar '{' . renderSeqB9 (map renderPairB9 kvs) . showChar '}'
  where
    renderPairB9 :: (String, Json) -> ShowS
    renderPairB9 (k, v) =
      showChar '"' . jsonEscapeB9 k . showString "\":" . renderJsonB9 v
    renderSeqB9 :: [ShowS] -> ShowS
    renderSeqB9 [] = id
    renderSeqB9 (x : xs) = x . renderRestB9 xs
    renderRestB9 :: [ShowS] -> ShowS
    renderRestB9 [] = id
    renderRestB9 (y : ys) = showChar ',' . y . renderRestB9 ys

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

-- Note [B3 CLR Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The B3 slice linearizes the remaining quadratic and multi-pass
-- machinery of the CLR runner, harness, corpus, and profiler layers
-- behind the exact legacy shapes (INV-QUAL-006: no benchmark-name
-- special-casing anywhere; every helper branches on structural
-- predicates only and carries no per-kernel paths):
--
-- * 'checkSamplesB3' (this module): one explicit strict recursion
--   records the NaN\/infinite\/negative flags, replacing the three
--   full 'any' traversals in 'meanNsChecked' with their error
--   priority unchanged;
-- * 'countIfB3' (this module): one explicit strict-recursion census
--   behind the exact legacy @length . filter@ shape (used for the
--   campaign failure tallies);
-- * 'ClrLiveMain' timing accumulators: the per-run 'push' closures
--   append on the right of an 'IORef' difference list instead of
--   left-nesting @(++)@, so @R@ runs cost @O(R)@ instead of
--   @O(R^2)@, with run order preserved;
-- * 'bodyCensusB3' ('ClrTelemetryProfiler'): one strict fold over
--   method bodies (with a fused inner instruction fold) replaces the
--   separate @sum@\/@length@\/@filter@ traversals behind
--   'staticMetricsIn';
-- * 'resolveEntryB3' ('ClrTelemetryProfiler'): one 'foldr' pass with
--   a single per-method lowering replaces the @filter@ plus two
--   comprehension traversals (each re-lowering every name) behind
--   'resolveEntryMethodIn', keeping exact-first priority and the
--   byte-identical ambiguous\/missing messages;
-- * 'reportCountsB3' ('ClrNofibHarness'): one strict fold reports
--   @(total, passed)@ behind 'nofibReportJsonB10', replacing the
--   separate @length@ and @length . filter@ traversals;
-- * 'findJstgEntryB3' ('ClrNofibHarness'): first-hit walk replacing
--   the @filter@-then-head build in 'runJstgIdentityLeg';
-- * 'queensAsmN' builders ('ClrNofibHarness'): right-nested
--   difference-list composition ('bodyB3'\/'candB3') replaces the
--   @concat@-over-comprehension plus @(++)@-chain assembly;
-- * 'lookupProgramB3' ('ClrLiveNofibCorpus'): first-hit walk with
--   exact-unique semantics replacing the @filter@-then-singleton
--   match in 'lookupProgram';
-- * 'findEntryB3' ('ClrNofibLiveExe'): single-pass exact-unique
--   method seek replacing the @filter@-then-match build in
--   'liveAsmFor';
-- * 'oneLineB3' ('ClrBenchMain'): 'ShowS' composition replacing the
--   @(++)@ chain in 'oneLine';
-- * 'mkNativeSourceB10' ('ClrLiveKernelCommon'): the indented value
--   bindings are shared across both splices instead of being mapped
--   twice.
--
-- The canonical MSTG->CIL lowering path is untouched (INV-TEST-004),
-- and every reference oracle ('lifeRef', 'totientRef', 'selSortRef',
-- 'primesLeRef', ...) keeps its exact meaning and values.
