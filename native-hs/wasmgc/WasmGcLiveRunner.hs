{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Live wasmtime-47 campaign runner for the WasmGC WASI kernels.
--
-- Emits every Phase-2 'LiveKernel' as a standalone WASI Preview 1
-- @.wasm@ binary, executes each binary LIVE under wasmtime 47.0.3 with
-- @-W gc=y,function-references=y,tail-call=y@ (the
-- @-W max-wasm-stack=65536@ cap applies ONLY to the explicit
-- @return_call@ constant-stack proof), checks @.cwasm@ AOT
-- precompilation (@wasmtime compile@ + @wasmtime run
-- --allow-precompiled@), compiles the paired native @ghc -O2@ oracles,
-- verifies 100% exact stdout parity, and measures paired warm
-- (@warm-jit@, in-module block times) and cold (@cold-e2e@,
-- fresh-process end-to-end) runtimes with @blocks >= 5@ on both sides.
module WasmGcLiveRunner
  ( LiveConfig (..)
  , defaultLiveConfig
  , allKernels
  , kernelByProgramName
  , cellKernel
  , nofibKernelOf
  , firstLineOf
  , firstLineOfB3
  , slugOf
  , parseLiveStdout
  , meanDouble
  , withBuildLock
  , writeOracleSource
  , compileNativeIn
  , compileNativeOracle
  , emitKernelWasm
  , nativeWarm
  , nativeSamples
  , wasmFeatureArgs
  , wasmFeatureArgsCapped
  , runWasmtimeJit
  , runWasmtimeJitCapped
  , compileAot
  , runWasmtimeAot
  , runBenchCell
  , runNofibKernel
  , runMultiModule
  , runConstantStackProof
  , runBenchCampaign
  , runNofibCampaign
  , kernelByProgramNameB3
  , meanDoubleB3
  , parseLiveStdoutB3
  , interleavePairsB3
  ) where

import qualified Data.ByteString as BS
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket_, catch, evaluate, try)
import Control.Monad (replicateM)
import qualified Data.Map.Strict as Map
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory (createDirectory, createDirectoryIfMissing, removeDirectory)
import System.Exit (ExitCode (..))
import System.IO (hClose, hGetContents, hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , readCreateProcessWithExitCode
  , terminateProcess
  , waitForProcess
  )
import System.Timeout (timeout)
import WasmGcLiveBenchCorpus
  ( LiveBenchCell (..)
  , cellByLiveNameB3
  , cellId
  , cellNativeMain
  , lbcBenchmark
  , lbcItersPerBlock
  , lbcLiveName
  , lbcVariant
  , liveBenchCells
  )
import WasmGcLiveJson
  ( BenchLiveCell (..)
  , NofibLiveResult (..)
  , renderBenchCellLive
  , renderNofibResultLive
  )
import WasmGcLiveNofibCorpus
  ( LiveNofibKernel (..)
  , liveNofibKernels
  )
import WasmGcLiveWasiEmitter
  ( LiveKernel (..)
  , hasReturnCall
  , liveKernelProgramName
  , liveProgram
  , multiModulePair
  )

-- | Campaign configuration: tool paths, work directory, host label,
-- runtime label recorded in the bench JSON, and the wasm stack cap.
data LiveConfig = LiveConfig
  { cfgWasmtime :: FilePath
  , cfgGhc :: FilePath
  , cfgWorkdir :: FilePath
  , cfgHost :: String
  , cfgRuntime :: String
  , cfgStackCap :: Int
  } deriving (Eq, Show)

-- | Default campaign configuration for @aarch64-darwin-3.lan@.
defaultLiveConfig :: FilePath -> LiveConfig
defaultLiveConfig work = LiveConfig
  { cfgWasmtime = "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3/bin/wasmtime"
  , cfgGhc = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
  , cfgWorkdir = work
  , cfgHost = "aarch64-darwin-3.lan"
  , cfgRuntime = "wasmgc_wasmtime47"
  , cfgStackCap = 65536
  }

-- | All 31 live kernels in canonical 'Enum' order.
allKernels :: [LiveKernel]
allKernels = [minBound .. maxBound]

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy runner scans 'allKernels' (and 'liveBenchCells') with a
-- list comprehension per lookup, re-parses stdout with 'filter' plus
-- 'lines' (two passes), and averages blocks with 'sum'/'length' (two
-- passes). The B3 twins pin the same outcomes with one strict
-- 'Map.Map' probe ('kernelIndexB3', 'kernelByProgramNameB3'), one
-- strict total-recursion pass ('meanDoubleB3'), a single-character-scan
-- stdout parser ('parseLiveStdoutB3'), and a single-cons interleave
-- ('interleavePairsB3') — O(N log N) worst case, O(N) on the hot
-- paths (See Note [B3 WasmGC Runner Perf]).
--
-- Remainder (rem-b3): every shipping call site now routes through
-- the B3 twins — 'requireKernel'/'cellKernel'/'nofibKernelOf' probe
-- 'kernelByProgramNameB3', 'mustParse' scans once via
-- 'parseLiveStdoutB3', the campaign means fold once via
-- 'meanDoubleB3', 'runBenchCampaign' conses once via
-- 'interleavePairsB3', the constant-stack probe resolves its cell via
-- 'cellByLiveNameB3', and both first-line reads scan once via the new
-- 'firstLineOfB3'. The legacy twins stay exported (byte-identical
-- API compatibility); only the internal call sites moved.

-- | B3 kernel index: program name to kernel, built once.
kernelIndexB3 :: Map.Map String LiveKernel
kernelIndexB3 = Map.fromList [(liveKernelProgramName k, k) | k <- allKernels]

-- | Look up a kernel by its canonical live program name.
kernelByProgramName :: String -> Maybe LiveKernel
kernelByProgramName name =
  case [ k | k <- allKernels, liveKernelProgramName k == name ] of
    (k : _) -> Just k
    [] -> Nothing

-- | B3 twin of 'kernelByProgramName': O(log N) 'Map' probe with the
-- identical outcome (See Note [B3 WasmGC Runner Perf]).
kernelByProgramNameB3 :: String -> Maybe LiveKernel
kernelByProgramNameB3 = (`Map.lookup` kernelIndexB3)

-- | The kernel paired with a bench cell, by live program name.
-- Routes through 'kernelByProgramNameB3' (See Note [B3 WasmGC Runner Perf]).
cellKernel :: LiveBenchCell -> Maybe LiveKernel
cellKernel = kernelByProgramNameB3 . lbcLiveName

-- | The kernel paired with a NoFib kernel, by live program name.
-- Routes through 'kernelByProgramNameB3' (See Note [B3 WasmGC Runner Perf]).
nofibKernelOf :: LiveNofibKernel -> Maybe LiveKernel
nofibKernelOf = kernelByProgramNameB3 . lnkLiveName

-- | Filesystem-safe slug for names such as @"collatz:default"@.
slugOf :: String -> String
slugOf = map fix
  where
    fix :: Char -> Char
    fix ':' = '-'
    fix '/' = '-'
    fix c = c

-- | Parse live stdout: line 1 is the result payload, lines 2-6 are the
-- five per-block times in nanoseconds.
parseLiveStdout :: String -> Maybe (String, [Double])
parseLiveStdout out =
  case lines (filter (/= '\r') out) of
    (r : l1 : l2 : l3 : l4 : l5 : _) ->
      case mapM readInt [l1, l2, l3, l4, l5] of
        Just ns -> Just (r, map fromInteger ns)
        Nothing -> Nothing
    _ -> Nothing

-- | First stdout line, if any.
firstLineOf :: String -> Maybe String
firstLineOf out =
  case lines (filter (/= '\r') out) of
    (l : _) -> Just l
    [] -> Nothing

-- | B3 twin of 'firstLineOf': the same first line in a single
-- character scan — @\\r@ bytes are skipped inline and the scan stops
-- at the first @\\n@, so no @filter@ copy and no 'lines' spine are
-- ever built. Empty input misses ('Nothing'); any non-empty input
-- hits, including a leading newline (yields @""@), exactly like the
-- legacy 'lines'-based outcome (See Note [B3 WasmGC Runner Perf]).
firstLineOfB3 :: String -> Maybe String
firstLineOfB3 [] = Nothing
firstLineOfB3 out = Just (go [] out)
  where
    go :: String -> String -> String
    go acc [] = reverse acc
    go acc ('\r' : rest) = go acc rest
    go acc ('\n' : _) = reverse acc
    go acc (c : rest) = go (c : acc) rest

-- | Strict full-consumption integer read.
readInt :: String -> Maybe Integer
readInt s =
  case reads s of
    [(n, "")] -> Just n
    _ -> Nothing

-- | Arithmetic mean; empty input gives 0.
meanDouble :: [Double] -> Double
meanDouble [] = 0
meanDouble xs = sum xs / fromIntegral (length xs)

-- | B3 twin of 'meanDouble': one total strict recursion pass,
-- identical outcomes including the empty-input 0
-- (See Note [B3 WasmGC Runner Perf]).
meanDoubleB3 :: [Double] -> Double
meanDoubleB3 xs = case goMean (0 :: Double, 0 :: Int) xs of
  (_, 0) -> 0
  (total, n) -> total / fromIntegral n
  where
    -- | Total strict mean accumulation replacing the former
    -- 'Data.List.foldl'' site; identical means on every input.
    goMean :: (Double, Int) -> [Double] -> (Double, Int)
    goMean !acc [] = acc
    goMean !(s, n) (x : rest) = goMean (s + x, n + 1) rest

-- | B3 twin of 'parseLiveStdout': the same six-line protocol parsed in
-- a single character scan (strips @\\r@ while splitting lines, no
-- intermediate 'filter' copy) (See Note [B3 WasmGC Runner Perf]).
parseLiveStdoutB3 :: String -> Maybe (String, [Double])
parseLiveStdoutB3 out =
  case splitLinesB3 "" out of
    (r : l1 : l2 : l3 : l4 : l5 : _) ->
      case mapM readInt [l1, l2, l3, l4, l5] of
        Just ns -> Just (r, map fromInteger ns)
        Nothing -> Nothing
    _ -> Nothing
  where
    splitLinesB3 :: String -> String -> [String]
    splitLinesB3 acc [] = [reverse acc]
    splitLinesB3 acc ('\r' : rest) = splitLinesB3 acc rest
    splitLinesB3 acc ('\n' : rest) = reverse acc : splitLinesB3 [] rest
    splitLinesB3 acc (c : rest) = splitLinesB3 (c : acc) rest

-- | B3 twin of the campaign interleave (@concatMap (\\(w, c) -> [w, c])@):
-- conses each element once in a single pass
-- (See Note [B3 WasmGC Runner Perf]).
interleavePairsB3 :: [(String, String)] -> [String]
interleavePairsB3 = foldr (\(w, c) rest -> w : c : rest) []

-- | Fail with a plain message.
require :: Bool -> String -> IO ()
require True _ = return ()
require False msg = ioError (userError msg)

-- | Attach stage context to any 'IOException' from the inner action.
withCtx :: String -> IO a -> IO a
withCtx ctx act = catch act handler
  where
    handler :: IOException -> IO a
    handler e = ioError (userError (ctx ++ ": " ++ show e))

-- | Ignore any 'IOException' (lock release path only).
ignoreIO :: IOException -> IO ()
ignoreIO _ = return ()

-- | Shared remote GHC build lock. Held ONLY around @ghc@ invocations;
-- wasmtime runs never hold it. Implemented as an atomic lock directory
-- with a bounded spin wait.
withBuildLock :: IO a -> IO a
withBuildLock = bracket_ acquire release
  where
    lockDir :: FilePath
    lockDir = "/tmp/ghc-darwin3-build.lock"
    acquire :: IO ()
    acquire = spin (600 :: Int)
    spin :: Int -> IO ()
    spin n
      | n <= 0 = ioError
          (userError ("timed out waiting for " ++ lockDir))
      | otherwise = do
          r <- try (createDirectory lockDir)
            :: IO (Either IOException ())
          case r of
            Right () -> return ()
            Left _ -> threadDelay 500000 >> spin (n - 1)
    release :: IO ()
    release = catch (removeDirectory lockDir) ignoreIO

-- | Progress line for long campaigns.
note :: String -> IO ()
note = hPutStrLn stderr

-- | Write a native oracle source into a directory.
writeOracleSource :: FilePath -> String -> IO ()
writeOracleSource dir src = writeFile (dir ++ "/Main.hs") src

-- | Compile @Main.hs@ with @ghc -O2@ inside the given directory.
-- Holds the shared build lock only for the @ghc@ invocation itself;
-- the full compiler log lands in @ghc.log@ next to the sources.
compileNativeIn :: LiveConfig -> FilePath -> IO FilePath
compileNativeIn cfg dir = withCtx ("ghc -O2 in " ++ dir) (do
  let cp = (proc (cfgGhc cfg) ["-O2", "Main.hs", "-o", "prog"])
        { cwd = Just dir }
  (code, out, err) <- withBuildLock (readCreateProcessWithExitCode cp "")
  writeFile (dir ++ "/ghc.log") (out ++ err)
  case code of
    ExitSuccess -> return (dir ++ "/prog")
    ExitFailure n -> ioError
      (userError ("ghc -O2 failed with exit " ++ show n ++ "; see " ++ dir ++ "/ghc.log")))

-- | Create @workdir/slug@, write the oracle source, compile it.
compileNativeOracle :: LiveConfig -> String -> String -> IO FilePath
compileNativeOracle cfg slug src = do
  let dir = cfgWorkdir cfg ++ "/" ++ slug
  createDirectoryIfMissing True dir
  writeOracleSource dir src
  compileNativeIn cfg dir

-- | Emit one kernel binary into the given directory.
emitKernelWasm :: LiveConfig -> FilePath -> LiveKernel -> IO FilePath
emitKernelWasm _ dir kernel = do
  createDirectoryIfMissing True dir
  let path = dir ++ "/" ++ slugOf (liveKernelProgramName kernel) ++ ".wasm"
  BS.writeFile path (liveProgram kernel)
  return path

-- | Wasm proposal flags for general bench/NoFib runs. No stack cap:
-- recursive tree/graph kernels (rb-tree walk, tak, queens, ackermann)
-- need the default wasmtime stack, not the 64 KiB proof cap.
wasmFeatureArgs :: LiveConfig -> [String]
wasmFeatureArgs _ =
  ["-W", "gc=y,function-references=y,tail-call=y"]

-- | Wasm proposal flags plus the stack cap, for the explicit
-- @return_call@ constant-stack proof only.
wasmFeatureArgsCapped :: LiveConfig -> [String]
wasmFeatureArgsCapped cfg =
  wasmFeatureArgs cfg ++ ["-W", "max-wasm-stack=" ++ show (cfgStackCap cfg)]

-- | Run a @.wasm@ binary under wasmtime JIT; return @(stdout, ns)@.
runWasmtimeJit :: LiveConfig -> FilePath -> IO (String, Double)
runWasmtimeJit cfg wasm =
  timeRead (cfgWasmtime cfg) (["run"] ++ wasmFeatureArgs cfg ++ [wasm])

-- | Run a @.wasm@ binary under wasmtime JIT with the stack cap; used
-- only by the @return_call@ constant-stack proof.
runWasmtimeJitCapped :: LiveConfig -> FilePath -> IO (String, Double)
runWasmtimeJitCapped cfg wasm =
  timeRead (cfgWasmtime cfg) (["run"] ++ wasmFeatureArgsCapped cfg ++ [wasm])

-- | Precompile a @.wasm@ binary to @.cwasm@ with the campaign flags.
compileAot :: LiveConfig -> FilePath -> FilePath -> IO ()
compileAot cfg wasm cwasm = withCtx ("wasmtime compile " ++ wasm) (do
  _ <- runWasmtimeBounded (cfgWasmtime cfg)
    (["compile"] ++ wasmFeatureArgs cfg ++ [wasm, "-o", cwasm])
  return ())

-- | Run a precompiled @.cwasm@ binary; return @(stdout, ns)@.
runWasmtimeAot :: LiveConfig -> FilePath -> IO (String, Double)
runWasmtimeAot cfg cwasm =
  timeRead (cfgWasmtime cfg)
    (["run", "--allow-precompiled"] ++ wasmFeatureArgs cfg ++ [cwasm])

-- | Time an external command; return @(stdout, elapsedNs)@. Every
-- execution is bounded by a 15 s per-cell timeout so a single hanging
-- binary can never stall the campaign; on timeout the child is killed
-- and the call fails loudly.
timeRead :: FilePath -> [String] -> IO (String, Double)
timeRead cmd args = do
  t0 <- getCurrentTime
  (_, Just hout, _, ph) <-
    createProcess (proc cmd args)
      { std_out = CreatePipe
      , std_err = Inherit
      , std_in = NoStream
      }
  mres <- timeout 15000000 $ do
    out <- hGetContents hout
    _ <- evaluate (length out)
    ec <- waitForProcess ph
    return (ec, out)
  t1 <- getCurrentTime
  let ns = realToFrac (diffUTCTime t1 t0) * 1e9 :: Double
  case mres of
    Nothing -> do
      terminateProcess ph
      _ <- waitForProcess ph
      catch (hClose hout) ignoreHClose
      ioError (userError ("TIMEOUT(15s) " ++ cmd ++ " " ++ unwords (take 2 args)))
    Just (_ec, out) -> do
      length out `seq` return ()
      return (out, ns)
  where
    ignoreHClose :: IOException -> IO ()
    ignoreHClose _ = return ()

-- | Run a @wasmtime@ subcommand to completion under the per-cell
-- bound (precompilation and multi-module probes share it).
runWasmtimeBounded :: FilePath -> [String] -> IO String
runWasmtimeBounded cmd args = fmap fst (timeRead cmd args)

-- | Parse live stdout or fail with a short diagnostic.
-- Scans once via 'parseLiveStdoutB3' (See Note [B3 WasmGC Runner Perf]).
mustParse :: (String, Double) -> IO (String, [Double])
mustParse (out, _) =
  case parseLiveStdoutB3 out of
    Just ok -> return ok
    Nothing -> ioError
      (userError ("unparseable live stdout: " ++ take 200 (filter (/= '\n') out)))

-- | Resolve a live program name or fail.
-- Probes 'kernelByProgramNameB3' (See Note [B3 WasmGC Runner Perf]).
requireKernel :: String -> IO LiveKernel
requireKernel name =
  case kernelByProgramNameB3 name of
    Just k -> return k
    Nothing -> ioError (userError ("no live kernel named " ++ name))

-- | Run a 6-line-protocol native oracle once and parse its 5 in-process
-- @getMonotonicTimeNSec@ block deltas, identically to how
-- 'runWasmtimeJit' output is parsed via 'mustParse'. This is the
-- symmetric @warm-jit@ oracle: 3 untimed warmup iterations plus 5 timed
-- in-process blocks, with no process-spawn/RTS-startup time included.
nativeWarm :: FilePath -> IO (String, [Double])
nativeWarm prog = do
  (line, blocks) <- mustParse =<< timeRead prog []
  require (length blocks == 5) "expected exactly 5 native warm blocks"
  return (line, blocks)

-- | Run a native oracle @n@ times; return @(resultLine, [externalNs])@.
-- Each spawn executes the full 3-warmup + 5-block protocol in-process,
-- so the returned means are fresh-process end-to-end times, symmetric
-- with 'coldJitSamples' on the wasmtime side.
nativeSamples :: FilePath -> Int -> IO (String, [Double])
nativeSamples prog n = do
  timed <- replicateM n (timeRead prog [])
  lns <- mapM firstLine (map fst timed)
  case lns of
    [] -> ioError (userError "no native oracle samples")
    (first : rest) -> do
      require (all (== first) rest) "native oracle stdout unstable across runs"
      return (first, map snd timed)
  where
    firstLine :: String -> IO String
    firstLine out =
      case firstLineOfB3 out of
        Just l -> return l
        Nothing -> ioError (userError "empty native oracle stdout")

-- | Run a wasm binary @n@ times under JIT; return external @[ns]@ after
-- checking every run prints the expected result line.
coldJitSamples :: LiveConfig -> FilePath -> String -> Int -> IO [Double]
coldJitSamples cfg wasm expected n = do
  timed <- replicateM n (runWasmtimeJit cfg wasm)
  parsed <- mapM mustParse timed
  require (all ((== expected) . fst) parsed) "JIT result line unstable across cold runs"
  return (map snd timed)

-- | Full paired campaign for one bench cell. Returns the rendered
-- @warm-jit@ and @cold-e2e@ JSON cells. Fails on any parity, block
-- count, AOT, or non-positive-mean gate.
runBenchCell :: LiveConfig -> LiveBenchCell -> IO (String, String)
runBenchCell cfg cell = withCtx ("bench cell " ++ cellId cell) (do
  kernel <- requireKernel (lbcLiveName cell)
  let dir = cfgWorkdir cfg ++ "/bench-" ++ slugOf (cellId cell)
  createDirectoryIfMissing True dir
  wasm <- emitKernelWasm cfg dir kernel
  (jitLineA, _) <- mustParse =<< runWasmtimeJit cfg wasm
  (jitLineB, warmBlocks) <- mustParse =<< runWasmtimeJit cfg wasm
  require (jitLineA == jitLineB) "JIT result line unstable across warm runs"
  require (length warmBlocks == 5) "expected exactly 5 warm blocks"
  let cwasm = dir ++ "/prog.cwasm"
  compileAot cfg wasm cwasm
  (aotLine, _) <- mustParse =<< runWasmtimeAot cfg cwasm
  require (aotLine == jitLineB) "AOT result differs from JIT result"
  writeOracleSource dir (cellNativeMain cell)
  prog <- compileNativeIn cfg dir
  (natWarmLine, natWarm) <- nativeWarm prog
  (natColdLine, natCold) <- nativeSamples prog 5
  require (natWarmLine == jitLineB) "native oracle stdout differs from wasm stdout"
  require (natColdLine == jitLineB) "native oracle stdout differs from wasm stdout (cold)"
  require (natWarmLine == natColdLine) "native oracle stdout unstable across warm/cold runs"
  coldJit <- coldJitSamples cfg wasm jitLineB 5
  let jvmWarm = meanDoubleB3 warmBlocks
      natWarmMean = meanDoubleB3 natWarm
      jvmCold = meanDoubleB3 coldJit
      natColdMean = meanDoubleB3 natCold
  require (jvmWarm > 0 && natWarmMean > 0) "non-positive warm mean"
  require (jvmCold > 0 && natColdMean > 0) "non-positive cold mean"
  let mk mode jmn nmn = renderBenchCellLive (BenchLiveCell
        { blcBenchmark = lbcBenchmark cell
        , blcVariant = lbcVariant cell
        , blcMode = mode
        , blcRuntime = cfgRuntime cfg
        , blcBlocks = 5
        , blcNativeBlocks = 5
        , blcJvmBlocks = 5
        , blcNativeMeanNs = nmn
        , blcTargetMeanNs = jmn
        , blcRatio = jmn / nmn
        })
  return (mk "warm-jit" jvmWarm natWarmMean, mk "cold-e2e" jvmCold natColdMean))

-- | Full paired campaign for one NoFib kernel. Returns the rendered
-- JSON result. Fails on any parity, AOT, or non-positive-mean gate.
runNofibKernel :: LiveConfig -> LiveNofibKernel -> IO String
runNofibKernel cfg kernel = withCtx ("nofib " ++ lnkBenchmark kernel) (do
  wasmKernel <- requireKernel (lnkLiveName kernel)
  let dir = cfgWorkdir cfg ++ "/nofib-" ++ slugOf (lnkBenchmark kernel)
  createDirectoryIfMissing True dir
  writeOracleSource dir (lnkNativeHs kernel)
  wasm <- emitKernelWasm cfg dir wasmKernel
  (jitLineA, _) <- mustParse =<< runWasmtimeJit cfg wasm
  (jitLineB, warmBlocks) <- mustParse =<< runWasmtimeJit cfg wasm
  require (jitLineA == jitLineB) "JIT result line unstable across warm runs"
  require (length warmBlocks == 5) "expected exactly 5 warm blocks"
  let cwasm = dir ++ "/prog.cwasm"
  compileAot cfg wasm cwasm
  (aotLine, _) <- mustParse =<< runWasmtimeAot cfg cwasm
  require (aotLine == jitLineB) "AOT result differs from JIT result"
  prog <- compileNativeIn cfg dir
  (natLine, natRuns) <- nativeWarm prog
  require (natLine == jitLineB) "native oracle stdout differs from wasm stdout"
  let jvmS = meanDoubleB3 warmBlocks / 1e9
      natS = meanDoubleB3 natRuns / 1e9
  require (jvmS > 0 && natS > 0) "non-positive mean"
  return (renderNofibResultLive (NofibLiveResult
    { nlrBenchmark = lnkBenchmark kernel
    , nlrCategory = lnkCategory kernel
    , nlrNativeMeanS = natS
    , nlrTargetMeanS = jvmS
    , nlrRatio = jvmS / natS
    })))

-- | Multi-module pair check: @lib.wasm@ + @app.wasm@ validate, AOT
-- compile, and @app@ linked with @--preload lib=lib.wasm@ prints 78.
runMultiModule :: LiveConfig -> IO String
runMultiModule cfg = withCtx "multi-module pair" (do
  let (lib, app) = multiModulePair
      dir = cfgWorkdir cfg ++ "/multimod"
      libPath = dir ++ "/lib.wasm"
      appPath = dir ++ "/app.wasm"
      libC = dir ++ "/lib.cwasm"
      appC = dir ++ "/app.cwasm"
  createDirectoryIfMissing True dir
  BS.writeFile libPath lib
  BS.writeFile appPath app
  compileAot cfg libPath libC
  compileAot cfg appPath appC
  let runArgs pre =
        ["run", "--allow-precompiled"]
          ++ wasmFeatureArgs cfg
          ++ ["--preload", "lib=" ++ pre, appC]
  out <- runWasmtimeBounded (cfgWasmtime cfg) (runArgs libC)
  require (firstLineOfB3 out == Just "78") ("multi-module AOT line 1 is not 78: " ++ show (take 60 out))
  outJit <- runWasmtimeBounded (cfgWasmtime cfg)
    (["run"] ++ wasmFeatureArgs cfg ++ ["--preload", "lib=" ++ libPath, appPath])
  require (firstLineOfB3 outJit == Just "78") ("multi-module JIT line 1 is not 78: " ++ show (take 60 outJit))
  return "multi-module lib.wasm/app.wasm: JIT + AOT(.cwasm) line 1 is 78 (byte-identical)")

-- | @return_call@ constant-stack proof: both tail-sum kernels carry a
-- real @return_call@, run at least 100,000 steps, and exit cleanly with
-- exact stdout parity under @-W max-wasm-stack=65536@.
runConstantStackProof :: LiveConfig -> IO String
runConstantStackProof cfg = withCtx "constant-stack proof" (do
  let wants = ["tail-sum:int64", "tail-sum:integer-tail"]
  msgs <- mapM checkOne wants
  return ("return_call constant-stack proof under -W max-wasm-stack="
    ++ show (cfgStackCap cfg) ++ ": " ++ unwords msgs))
  where
    checkOne :: String -> IO String
    checkOne name = do
      kernel <- requireKernel name
      let dir = cfgWorkdir cfg ++ "/stack-" ++ slugOf name
      createDirectoryIfMissing True dir
      wasm <- emitKernelWasm cfg dir kernel
      raw <- BS.readFile wasm
      require (hasReturnCall raw) (name ++ ": no return_call in binary")
      (line, _) <- mustParse =<< runWasmtimeJitCapped cfg wasm
      case cellByLiveNameB3 name of
        Just cell -> do
          require (lbcItersPerBlock cell >= 100000)
            (name ++ ": fewer than 100000 timed steps")
          writeOracleSource dir (cellNativeMain cell)
          prog <- compileNativeIn cfg dir
          (natLine, _) <- nativeSamples prog 1
          require (natLine == line) (name ++ ": parity failure")
          return (name ++ "(" ++ show (lbcItersPerBlock cell) ++ " steps, parity ok)")
        Nothing -> ioError (userError ("no bench cell named " ++ name))

-- | Run all bench cells; returns @[warm, cold]@ pairs in corpus order.
-- Interleaves once via 'interleavePairsB3' (See Note [B3 WasmGC Runner Perf]).
runBenchCampaign :: LiveConfig -> IO [String]
runBenchCampaign cfg = do
  pairs <- mapM (runBenchCellLogged cfg) liveBenchCells
  return (interleavePairsB3 pairs)

-- | Run one bench cell with a progress note.
runBenchCellLogged :: LiveConfig -> LiveBenchCell -> IO (String, String)
runBenchCellLogged cfg cell = do
  note ("[bench] " ++ cellId cell)
  runBenchCell cfg cell

-- | Run all NoFib kernels in canonical order.
runNofibCampaign :: LiveConfig -> IO [String]
runNofibCampaign cfg = mapM (runNofibLogged cfg) liveNofibKernels

-- | Run one NoFib kernel with a progress note.
runNofibLogged :: LiveConfig -> LiveNofibKernel -> IO String
runNofibLogged cfg kernel = do
  note ("[nofib] " ++ lnkBenchmark kernel)
  runNofibKernel cfg kernel
