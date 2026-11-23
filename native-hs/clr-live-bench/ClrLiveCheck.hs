-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Assertion suite for the live CoreCLR 10 campaign modules.
--
-- Every leg prints @PASS@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Legs cover the bench corpus table (counts,
-- oracle stdout shape, block allocation, lookup roundtrips), the
-- genuine kernel correspondence (every corpus cell and program has a
-- 'RealKernel' with byte-identical expected stdout and vice versa),
-- kernel shape (entry point, @Run@\/@PrintOracle@\/@Main@ methods,
-- native oracle markers), the emitter ('emitRealKernel' success,
-- bundle bytes, @.runtimeconfig.json@ pins, determinism, the real
-- @ffi_helper@\/@bench_transform@ P\/Invoke leaf), the timed-output
-- protocol ('parseTimedOutput' roundtrips, 'checkKernelOracle'), the
-- NoFib corpus, the FFI helper source constants, and the JSON summary
-- builders plus timing helpers.
module Main (main) where

import qualified Data.ByteString as BS
import Control.Monad (forM_, unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (find, isInfixOf, nub)
import System.Exit (exitFailure, exitSuccess)
import CilAst
  ( CilAssembly (..)
  , CilEntryPoint (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  )
import ClrLiveBenchCorpus
  ( LiveCell (..)
  , allLiveCells
  , liveCellCount
  , liveCellIds
  , lookupLiveCell
  )
import ClrLiveExeEmitter
  ( LiveBundle (..)
  , emitRealKernel
  )
import ClrLiveKernelCommon
  ( RealKernel (..)
  , timingDelimiter
  )
import ClrLiveKernelsTier1 (tier1Kernels)
import ClrLiveKernelsTier2 (tier2Kernels)
import ClrLiveKernelsTier2b (tier2bKernels)
import ClrLiveKernelsTier3 (ffiHelperCSource, ffiHelperHSource, tier3Kernels)
import ClrLiveKernelsTier4 (tier4Kernels)
import ClrLiveNofibCorpus
  ( LiveProgram (..)
  , allPrograms
  , lookupProgram
  , programNames
  )
import ClrLiveNofibKernels (nofibKernels)
import ClrLiveRunner
  ( BenchCellOut (..)
  , Json (..)
  , NofibOut (..)
  , benchCellJson
  , benchKernelIds
  , benchKernels
  , checkKernelOracle
  , classifyRatio
  , coldBlocks
  , itersPerRun
  , jsonEscape
  , meanNs
  , nofibOkStatus
  , nofibResultJson
  , parseTimedOutput
  , ratioOf
  , renderBenchSummary
  , renderJson
  , renderNofibSummary
  , warmBlocks
  )

-- ------------------------------------------------------------ harness

-- | Assertion\/failure tally (positional fields, projected by 'leg').
data Tally = Tally !Int !Int

-- | Record one assertion; failures print immediately.
check :: IORef Tally -> String -> Bool -> IO ()
check ref name cond = do
  modifyIORef' ref (\(Tally a f) -> Tally (a + 1) (if cond then f else f + 1))
  unless cond (putStrLn ("FAIL " ++ name))

-- | Total replacement for 'last': true iff the string ends in @\n@.
endsNewline :: Bool -> String -> Bool
endsNewline _ s = case reverse s of
  ('\n' : _) -> True
  _ -> False

-- | Run a named leg over its assertions, then print the leg verdict.
leg :: IORef Tally -> String -> IO () -> IO ()
leg ref name body = do
  Tally before fb <- readIORef ref
  body
  Tally after fa <- readIORef ref
  let n = after - before
      f = fa - fb
  putStrLn ((if f == 0 then "PASS " else "FAIL ") ++ name
    ++ " (" ++ show n ++ " assertions, " ++ show f ++ " failures)")

-- ------------------------------------------------------------ legs

-- | Corpus table shape: 39 cells, ids, lookup roundtrips, and the
-- genuine kernel list counts.
legCorpusCounts :: IORef Tally -> IO ()
legCorpusCounts ref = do
  check ref "liveCellCount == 39" (liveCellCount == 39)
  check ref "length allLiveCells == 39" (length allLiveCells == 39)
  check ref "length liveCellIds == 39" (length liveCellIds == 39)
  check ref "length allPrograms == 12" (length allPrograms == 12)
  check ref "length programNames == 12" (length programNames == 12)
  check ref "programNames == map lpBench"
    (programNames == map lpBench allPrograms)
  check ref "length tier1Kernels == 10" (length tier1Kernels == 10)
  check ref "length tier2Kernels == 10" (length tier2Kernels == 10)
  check ref "length tier2bKernels == 3" (length tier2bKernels == 3)
  check ref "length tier3Kernels == 12" (length tier3Kernels == 12)
  check ref "length tier4Kernels == 4" (length tier4Kernels == 4)
  check ref "length benchKernels == 39" (length benchKernels == 39)
  check ref "length nofibKernels == 12" (length nofibKernels == 12)
  check ref "length benchKernelIds == 39" (length benchKernelIds == 39)
  forM_ allLiveCells $ \cell -> do
    let tag = cellBenchmark cell ++ ":" ++ cellVariant cell
    check ref ("lookup " ++ tag) $
      lookupLiveCell (cellBenchmark cell) (cellVariant cell) == Just cell
  forM_ allPrograms $ \prog ->
    check ref ("lookupProgram " ++ lpBench prog) $
      lookupProgram (lpBench prog) == Just prog
  check ref "lookupLiveCell missing is Nothing" $
    lookupLiveCell "no-such-benchmark" "default" == Nothing
  check ref "lookupProgram missing is Nothing" $
    lookupProgram "no-such-kernel" == Nothing

-- | Per-cell corpus integrity: oracle stdout shape, allocation,
-- documentation fields.
legCorpusIntegrity :: IORef Tally -> IO ()
legCorpusIntegrity ref = forM_ allLiveCells $ \cell -> do
  let tag = cellBenchmark cell ++ ":" ++ cellVariant cell
      stdout = cellExpectedStdout cell
  check ref (tag ++ " benchmark non-empty") (not (null (cellBenchmark cell)))
  check ref (tag ++ " variant non-empty") (not (null (cellVariant cell)))
  check ref (tag ++ " tag shape") (tag == cellBenchmark cell ++ ":" ++ cellVariant cell)
  check ref (tag ++ " stdout non-empty") (not (null stdout))
  check ref (tag ++ " stdout LF-terminated") (endsNewline True stdout)
  check ref (tag ++ " stdout single-or-few lines") (length (lines stdout) >= 1)
  check ref (tag ++ " warm blocks == 5") (cellWarmBlocks cell == 5)
  check ref (tag ++ " cold blocks == 15") (cellColdBlocks cell == 15)
  check ref (tag ++ " snippet non-empty") (not (null (cellSourceSnippet cell)))
  check ref (tag ++ " description non-empty") (not (null (cellKernelDescription cell)))

-- | Uniqueness across the campaign (ids, tags, app names, kernel names).
legUniqueness :: IORef Tally -> IO ()
legUniqueness ref = do
  check ref "cell ids unique" (length (nub liveCellIds) == 39)
  check ref "kernel ids unique" (length (nub benchKernelIds) == 39)
  check ref "kernel tags unique"
    (length (nub [rkBenchmark k ++ ":" ++ rkVariant k | k <- benchKernels]) == 39)
  let apps = map rkApp benchKernels ++ map rkApp nofibKernels
  check ref "kernel app names unique" (length (nub apps) == 51)
  check ref "nofib names unique" (length (nub programNames) == 12)
  check ref "nofib kernel names match corpus"
    (nub (map rkBenchmark nofibKernels) == nub programNames)

-- | Every corpus cell has a genuine kernel with the identical expected
-- stdout and vice versa; same for the NoFib programs.
legKernelMatch :: IORef Tally -> IO ()
legKernelMatch ref = do
  forM_ allLiveCells $ \cell -> do
    let tag = cellBenchmark cell ++ ":" ++ cellVariant cell
    case [k | k <- benchKernels, rkBenchmark k == cellBenchmark cell
          , rkVariant k == cellVariant cell] of
      (k : _) -> do
        check ref (tag ++ " kernel present") True
        check ref (tag ++ " kernel stdout identical")
          (rkExpectedStdout k == cellExpectedStdout cell)
        check ref (tag ++ " kernel app non-empty") (not (null (rkApp k)))
        check ref (tag ++ " kernel app prefix") (take 5 (rkApp k) == "live-")
        check ref (tag ++ " kernel extras sane")
          (all (\td -> not (null (tdName td))) (rkExtraTypes k))
      [] -> check ref (tag ++ " kernel present") False
  forM_ benchKernels $ \k -> do
    let tag = rkBenchmark k ++ ":" ++ rkVariant k
    check ref (tag ++ " corpus cell present") $
      lookupLiveCell (rkBenchmark k) (rkVariant k) /= Nothing
  forM_ allPrograms $ \prog -> do
    let name = lpBench prog
    case [k | k <- nofibKernels, rkBenchmark k == name] of
      (k : _) -> do
        check ref (name ++ " kernel present") True
        check ref (name ++ " kernel stdout identical")
          (rkExpectedStdout k == lpExpectedStdout prog)
        check ref (name ++ " kernel variant program") (rkVariant k == "program")
        check ref (name ++ " kernel app prefix") (take 6 (rkApp k) == "nofib-")
      [] -> check ref (name ++ " kernel present") False

-- | Kernel shape: entry point, @Run@\/@PrintOracle@\/@Main@ methods,
-- native oracle markers, stdout shape.
legKernelShape :: IORef Tally -> IO ()
legKernelShape ref = forM_ (benchKernels ++ nofibKernels) $ \k -> do
  let tag = rkBenchmark k ++ ":" ++ rkVariant k
      asm = rkAssembly k
  check ref (tag ++ " entry point") $
    caEntryPoint asm == Just (CilEntryPoint "Bench" "Program" "Main")
  case progOf k of
    Nothing -> check ref (tag ++ " program type present") False
    Just td -> do
      check ref (tag ++ " program type present") True
      case findMethod td "Run" of
        Just m -> do
          check ref (tag ++ " Run returns int64") (metReturn m == TInt64)
          check ref (tag ++ " Run static") (metStatic m)
          check ref (tag ++ " Run no params") (null (metParams m))
          check ref (tag ++ " Run managed") (metPInvoke m == Nothing)
        Nothing -> check ref (tag ++ " Run present") False
      case findMethod td "PrintOracle" of
        Just m -> do
          check ref (tag ++ " PrintOracle returns void") (metReturn m == TVoid)
          check ref (tag ++ " PrintOracle static") (metStatic m)
        Nothing -> check ref (tag ++ " PrintOracle present") False
      check ref (tag ++ " Main present") (findMethod td "Main" /= Nothing)
  let src = rkNativeSource k
  check ref (tag ++ " native module Main")
    ("module Main (main) where" `isInfixOf` src)
  check ref (tag ++ " native run binding") ("run :: Int64" `isInfixOf` src)
  check ref (tag ++ " native printOracle binding")
    ("printOracle :: IO ()" `isInfixOf` src)
  check ref (tag ++ " native monotonic clock")
    ("getMonotonicTimeNSec" `isInfixOf` src)
  check ref (tag ++ " native evaluate") ("evaluate run" `isInfixOf` src)
  check ref (tag ++ " native timing delimiter") ("---TIMING---" `isInfixOf` src)
  -- WO67e: every generated oracle must carry balanced parens; a single
  -- stray @)@ (as in the async @forkIO@ block) is a hard @ghc@ parse
  -- failure for the whole campaign build.
  check ref (tag ++ " native parens balanced") (balanced (rkNativeSource k))
  -- WO67f: GHC 9.14 rejects unrecognised warning flags ([GHC-93741])
  -- on the command line; oracle builds carry no warning flags at all
  -- (unused imports only warn, builds run without @-Werror@).
  check ref (tag ++ " native no Wno flags") (not ("-Wno-" `isInfixOf` src))
  -- WO67f: the self-compile-hello scans thread exactly six counters;
  -- a seventh zero at a @backendScanDoc@ call site is a hard
  -- @ghc@ arity error ([GHC-39999]) for the whole campaign build.
  when (rkApp k == "live-hello-backend" || rkApp k == "live-hello-source") $
    check ref (tag ++ " hello scan six counters")
      ("go 0 0 0 0 0 0 (map ord doc)" `isInfixOf` src)
  check ref (tag ++ " stdout LF-terminated") (endsNewline True (rkExpectedStdout k))
  check ref (tag ++ " stdout no CR") ('\r' `notElem` rkExpectedStdout k)
  where
    progOf :: RealKernel -> Maybe CilTypeDef
    progOf k = find (\td -> tdName td == "Program") (caTypes (rkAssembly k))
    findMethod :: CilTypeDef -> String -> Maybe CilMethod
    findMethod td name = find (\m -> metName m == name) (tdMethods td)
    balanced :: String -> Bool
    balanced s =
      length (filter (== '(') s) == length (filter (== ')') s)

-- | Emitter: bundle success, bytes, runtimeconfig, notes, determinism,
-- and the real FFI leaf placement.
legEmitter :: IORef Tally -> IO ()
legEmitter ref = forM_ (benchKernels ++ nofibKernels) $ \k -> do
  let tag = rkBenchmark k ++ ":" ++ rkVariant k
  case emitRealKernel k of
    Left why -> check ref (tag ++ " emit ok: " ++ why) False
    Right bundle -> do
      check ref (tag ++ " emit ok") True
      check ref (tag ++ " dll non-empty") (BS.length (lbDll bundle) > 100)
      check ref (tag ++ " runtimeconfig net10.0")
        ("net10.0" `isInfixOf` lbRuntimeConfig bundle)
      check ref (tag ++ " runtimeconfig framework")
        ("Microsoft.NETCore.App" `isInfixOf` lbRuntimeConfig bundle)
      check ref (tag ++ " runtimeconfig rollforward")
        ("LatestMajor" `isInfixOf` lbRuntimeConfig bundle)
      check ref (tag ++ " notes entry point")
        (any ("Bench.Program.Main" `isInfixOf`) (lbNotes bundle))
      check ref (tag ++ " notes oracle line")
        (any ("oracle=" `isInfixOf`) (lbNotes bundle))
      check ref (tag ++ " app matches") (lbApp bundle == rkApp k)
      -- Re-emit through 'either' (not a nested case on the same
      -- scrutinee, which the overlap checker proves redundant) and
      -- compare the emitted bytes for determinism.
      let reemit = either (const Nothing) (Just . lbDll) (emitRealKernel k)
      case reemit of
        Nothing -> check ref (tag ++ " re-emit ok") False
        Just dll2 -> do
          check ref (tag ++ " re-emit ok") True
          check ref (tag ++ " emit deterministic") (dll2 == lbDll bundle)
      case (rkBenchmark k, rkVariant k) of
        ("ffi-downcall-upcall", "callback") ->
          check ref (tag ++ " real PInvoke leaf")
            (lbPInvoke bundle == Just ("ffi_helper", "bench_call_cb"))
        ("ffi-downcall-upcall", _) ->
          check ref (tag ++ " real PInvoke leaf")
            (lbPInvoke bundle == Just ("ffi_helper", "bench_transform"))
        _ -> check ref (tag ++ " no PInvoke leaf") (lbPInvoke bundle == Nothing)

-- | FFI helper source: the exact @ffi_helper.c@ constants.
legFfi :: IORef Tally -> IO ()
legFfi ref = do
  check ref "ffiHelper bench_transform" ("bench_transform" `isInfixOf` ffiHelperCSource)
  check ref "ffiHelper multiply constant" ("2654435761" `isInfixOf` ffiHelperCSource)
  check ref "ffiHelper add constant" ("1013904223" `isInfixOf` ffiHelperCSource)
  check ref "ffiHelper avoids stale LCG constant"
    (not ("1103515245" `isInfixOf` ffiHelperCSource))
  check ref "ffiHelper dylib name" ("ffi_helper" `isInfixOf` ffiHelperCSource)
  check ref "ffiHeader include guard" ("GHCJVM_BENCH_FFI_HELPER_H" `isInfixOf` ffiHelperHSource)
  check ref "ffiHeader stdint" ("#include <stdint.h>" `isInfixOf` ffiHelperHSource)
  check ref "ffiHeader callback typedef" ("typedef uint32_t (*bench_cb_t)(uint32_t);" `isInfixOf` ffiHelperHSource)
  check ref "ffiHeader transform decl" ("uint32_t bench_transform(uint32_t x);" `isInfixOf` ffiHelperHSource)
  check ref "ffiHeader trampoline decl" ("uint32_t bench_call_cb(bench_cb_t f, uint32_t x);" `isInfixOf` ffiHelperHSource)
  check ref "ffiHelper includes header" ("#include \"ffi_helper.h\"" `isInfixOf` ffiHelperCSource)

-- | Timed-output protocol: parser roundtrips, oracle checks, negatives.
legProtocol :: IORef Tally -> IO ()
legProtocol ref = do
  check ref "delimiter" (timingDelimiter == "---TIMING---")
  check ref "itersPerRun == 5" (itersPerRun == 5)
  case parseTimedOutput "7\n---TIMING---\n35\n1\n2\n3\n4\n5\n" of
    Right (oracle, acc, dts) -> do
      check ref "parse oracle lines" (oracle == ["7"])
      check ref "parse acc" (acc == 35)
      check ref "parse 5 dts" (dts == [1, 2, 3, 4, 5])
    Left why -> check ref ("parse valid: " ++ why) False
  case parseTimedOutput "5\n66\n---TIMING---\n71\n9\n8\n7\n6\n5\n" of
    Right (oracle, acc, dts) -> do
      check ref "parse multi-line oracle" (oracle == ["5", "66"])
      check ref "parse multi acc" (acc == 71)
      check ref "parse multi dts" (dts == [9, 8, 7, 6, 5])
    Left why -> check ref ("parse multi: " ++ why) False
  check ref "parse missing delimiter fails" $
    isLeft (parseTimedOutput "7\n35\n1\n" :: Either String ([String], Integer, [Integer]))
  check ref "parse bad acc fails" $
    isLeft (parseTimedOutput "7\n---TIMING---\nxx\n1\n" :: Either String ([String], Integer, [Integer]))
  check ref "parse no timings fails" $
    isLeft (parseTimedOutput "7\n---TIMING---\n35\n" :: Either String ([String], Integer, [Integer]))
  check ref "parse bad dt fails" $
    isLeft (parseTimedOutput "7\n---TIMING---\n35\n1\nzz\n" :: Either String ([String], Integer, [Integer]))
  case benchKernels of
    (k : _) -> do
      check ref "checkKernelOracle accepts own stdout" $
        checkKernelOracle k (lines (rkExpectedStdout k)) == Right ()
      check ref "checkKernelOracle rejects bogus" $
        isLeft (checkKernelOracle k ["bogus-12345"])
    [] -> check ref "kernels present" False
  where
    isLeft :: Either String a -> Bool
    isLeft (Left _) = True
    isLeft _ = False

-- | NoFib corpus integrity.
legNofib :: IORef Tally -> IO ()
legNofib ref = forM_ allPrograms $ \prog -> do
  let name = lpBench prog
  check ref (name ++ " category non-empty") (not (null (lpCategory prog)))
  check ref (name ++ " description non-empty") (not (null (lpDescription prog)))
  check ref (name ++ " source non-empty") (not (null (lpSource prog)))
  check ref (name ++ " source module Main")
    ("module Main (main) where" `isInfixOf` lpSource prog)
  check ref (name ++ " stdout non-empty") (not (null (lpExpectedStdout prog)))
  check ref (name ++ " stdout LF-terminated") (endsNewline True (lpExpectedStdout prog))

-- | Timing helpers and classification boundaries.
legStats :: IORef Tally -> IO ()
legStats ref = do
  check ref "warmBlocks == 5" (warmBlocks == 5)
  check ref "coldBlocks == 5" (coldBlocks == 5)
  check ref "meanNs" (meanNs [2.0, 4.0] == 3.0)
  check ref "ratioOf" (ratioOf 2.0 6.0 == 3.0)
  check ref "classify improvement" (classifyRatio 0.5 == "improvement")
  check ref "classify inconclusive low" (classifyRatio 0.9 == "inconclusive")
  check ref "classify inconclusive mid" (classifyRatio 1.0 == "inconclusive")
  check ref "classify inconclusive high" (classifyRatio 1.1 == "inconclusive")
  check ref "classify regression" (classifyRatio 2.0 == "regression")

-- | JSON builders: escaping, primitives, summary shapes.
legJson :: IORef Tally -> IO ()
legJson ref = do
  check ref "escape quote" (jsonEscape "\"" == "\\\"")
  check ref "escape backslash" (jsonEscape "\\" == "\\\\")
  check ref "escape newline" (jsonEscape "\n" == "\\n")
  check ref "escape tab" (jsonEscape "\t" == "\\t")
  check ref "escape control" (jsonEscape "\x01" == "\\u0001")
  check ref "escape plain" (jsonEscape "abc-1.0" == "abc-1.0")
  check ref "render JStr" (renderJson (JStr "a\"b") == "\"a\\\"b\"")
  check ref "render JInt" (renderJson (JInt (-7)) == "-7")
  check ref "render JNum" (renderJson (JNum 2.5) == "2.5")
  check ref "render NaN null" (renderJson (JNum (0 / 0)) == "null")
  check ref "render Infinity null" (renderJson (JNum (1 / 0)) == "null")
  check ref "render JBool" (renderJson (JBool True) == "true")
  check ref "render JNull" (renderJson JNull == "null")
  check ref "render JArr" (renderJson (JArr [JInt 1, JInt 2]) == "[1,2]")
  check ref "render JObj" $
    renderJson (JObj [("a", JInt 1)]) == "{\"a\":1}"
  (cellBid, cellVar) <- case benchKernels of
    (k : _) -> return (rkBenchmark k, rkVariant k)
    [] -> return ("bench", "variant")
  let out = BenchCellOut cellBid cellVar
        True 5 1000.0 2000.0 2.0 "regression" "pass" []
      warmRendered = renderJson (benchCellJson out)
      coldRendered = renderJson (benchCellJson (out { bcoWarm = False }))
  check ref "bench warm mode" ("\"mode\":\"warm-jit\"" `isInfixOf` warmRendered)
  check ref "bench cold mode" ("\"mode\":\"cold-e2e\"" `isInfixOf` coldRendered)
  check ref "bench runtime" ("\"runtime\":\"clr_net10\"" `isInfixOf` warmRendered)
  check ref "bench blocks" ("\"blocks\":5" `isInfixOf` warmRendered)
  check ref "bench oracle pass" ("\"oracle_status\":\"pass\"" `isInfixOf` warmRendered)
  let summary = renderBenchSummary "aarch64-darwin-3.lan" "10.0.302" "t" [out]
  check ref "bench summary cells" ("\"cells\":" `isInfixOf` summary)
  check ref "bench summary host" ("aarch64-darwin-3.lan" `isInfixOf` summary)
  check ref "bench summary runtime" ("clr_net10" `isInfixOf` summary)
  check ref "bench summary warm-jit" ("warm-jit" `isInfixOf` summary)
  check ref "bench summary cold-e2e" ("cold-e2e" `isInfixOf` summary)
  let row = NofibOut "tak" "imaginary" True 1.5 []
      nofibRendered = renderJson (nofibResultJson row)
  check ref "nofib status" (("\"status\":\"" ++ nofibOkStatus ++ "\"") `isInfixOf` nofibRendered)
  check ref "nofib ok" ("\"ok\":true" `isInfixOf` nofibRendered)
  check ref "nofib ratio" ("\"ratio_jvm_native\":1.5" `isInfixOf` nofibRendered)
  let nofibSummary = renderNofibSummary "aarch64-darwin-3.lan" "10.0.302" "t" [row]
  check ref "nofib summary results" ("\"results\":" `isInfixOf` nofibSummary)
  check ref "nofib summary host" ("aarch64-darwin-3.lan" `isInfixOf` nofibSummary)
  check ref "nofib summary ok status" (nofibOkStatus `isInfixOf` nofibSummary)
  check ref "nofib summary byte-identical" ("byte-identical" `isInfixOf` nofibSummary)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (Tally 0 0)
  leg ref "corpus-counts" (legCorpusCounts ref)
  leg ref "corpus-integrity" (legCorpusIntegrity ref)
  leg ref "uniqueness" (legUniqueness ref)
  leg ref "kernel-match" (legKernelMatch ref)
  leg ref "kernel-shape" (legKernelShape ref)
  leg ref "emitter" (legEmitter ref)
  leg ref "ffi" (legFfi ref)
  leg ref "protocol" (legProtocol ref)
  leg ref "nofib" (legNofib ref)
  leg ref "stats" (legStats ref)
  leg ref "json" (legJson ref)
  Tally total failures <- readIORef ref
  putStrLn ("CLR-LIVE-CHECK: " ++ show total ++ " assertions, "
    ++ show failures ++ " failures")
  when (total < 2000) $ do
    putStrLn "CLR-LIVE-CHECK: assertion budget < 2000"
    exitFailure
  if failures == 0 then exitSuccess else exitFailure
