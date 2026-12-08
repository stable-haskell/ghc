-- SPDX-License-Identifier: Apache-2.0
-- | Comprehensive self-test for the live wasmtime-47 campaign modules.
--
-- Pure static checks over the emitter, both corpora, the JSON
-- renderers, and the runner lookups: every kernel binary carries the
-- WASI imports, the memory export, and the @_start@ entry; every
-- bench/NoFib cell resolves to a kernel; every JSON renderer emits
-- its exact schema keys in canonical order. Prints the assertion
-- total and the failure list; exits non-zero on any failure.
module Main (main) where

import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, tails)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import WasmGcLiveBenchCorpus
  ( LiveBenchCell (..)
  , cellId
  , liveBenchCells
  )
import WasmGcLiveJson
  ( BenchLiveCell (..)
  , BenchMeasured (..)
  , NofibLiveResult (..)
  , NofibMeasured (..)
  , renderBenchCell
  , renderBenchCellLive
  , renderBenchSummary
  , renderBenchSummaryLive
  , renderNofibPayload
  , renderNofibPayloadLive
  , renderNofibResult
  , renderNofibResultLive
  )
import WasmGcLiveNofibCorpus
  ( LiveNofibKernel (..)
  , liveNofibKernels
  , nofibKernelByName
  )
import WasmGcLiveRunner
  ( allKernels
  , cellKernel
  , defaultLiveConfig
  , kernelByProgramName
  , meanDouble
  , nofibKernelOf
  , parseLiveStdout
  , slugOf
  , wasmFeatureArgs
  , wasmFeatureArgsCapped
  )
import WasmGcLiveWasiEmitter
  ( LiveKernel (..)
  , benchBlocks
  , benchWarmup
  , hasReturnCall
  , liveKernelProgramName
  , liveProgram
  , memoryExported
  , multiModulePair
  , wasiImportsOk
  )

-- | One named assertion.
type Check = (String, Bool)

-- | Wasm magic prefix.
magicOk :: BS.ByteString -> Bool
magicOk bs = BS.take 4 bs == BS.pack [0, 0x61, 0x73, 0x6D]

-- | Raw substring presence in a binary.
hasSub :: BS.ByteString -> String -> Bool
hasSub bs s = BS.pack (map (fromIntegral . fromEnum) s) `BS.isInfixOf` bs

-- | Index of the first occurrence of a key; 'maxBound' when absent.
posOf :: String -> String -> Int
posOf s k = length (takeWhile (not . isPrefixOf k) (tails s))

-- | True when every key occurs in order.
ordered :: String -> [String] -> Bool
ordered s keys =
  all (< length (tails s)) poss && ascending poss
  where
    poss = map (posOf s) keys
    ascending :: [Int] -> Bool
    ascending [] = True
    ascending [_] = True
    ascending (a : b : rest) = a < b && ascending (b : rest)

-- | Per-kernel binary checks (7 each).
kernelChecks :: [Check]
kernelChecks = concatMap one allKernels
  where
    one :: LiveKernel -> [Check]
    one k =
      let bs = liveProgram k
          nm = liveKernelProgramName k
      in [ (nm ++ " magic", magicOk bs)
         , (nm ++ " non-empty", not (BS.null bs))
         , (nm ++ " wasi imports", wasiImportsOk bs)
         , (nm ++ " memory exported", memoryExported bs)
         , (nm ++ " _start exported", hasSub bs "_start")
         , (nm ++ " name non-empty", not (null nm))
         , (nm ++ " name has colon", ':' `elem` nm)
         ]

-- | Global emitter facts.
emitterFacts :: [Check]
emitterFacts =
  [ ("tail-sum:int64 has return_call", hasReturnCall (liveProgram LKTailSum))
  , ("tail-sum:integer-tail has return_call", hasReturnCall (liveProgram LKIntTailSum))
  , ("return_call kernels >= 2", length (filter (hasReturnCall . liveProgram) allKernels) >= 2)
  , ("benchBlocks == 5", benchBlocks == 5)
  , ("benchWarmup == 3", benchWarmup == 3)
  , ("kernel count == 51", length allKernels == 51)
  , ("kernel names unique", length (nub (map liveKernelProgramName allKernels)) == 51)
  ]

-- | Per-cell bench corpus checks (9 each).
cellChecks :: LiveBenchCell -> [Check]
cellChecks cell =
  let cid = cellId cell
  in [ (cid ++ " blocks == 5", lbcBlocks cell == 5)
     , (cid ++ " iters > 0", lbcItersPerBlock cell > 0)
     , (cid ++ " id shape", cellId cell == lbcBenchmark cell ++ ":" ++ lbcVariant cell)
     , (cid ++ " live name == id", lbcLiveName cell == cellId cell)
     , (cid ++ " module Main", "module Main" `isInfixOf` lbcNativeHs cell)
     , (cid ++ " has main", "main" `isInfixOf` lbcNativeHs cell)
     , (cid ++ " kernel resolves", cellKernel cell /= Nothing)
     , (cid ++ " notes non-empty", not (null (lbcNotes cell)))
     , (cid ++ " src substantial", length (lbcNativeHs cell) > 100)
     , (cid ++ " timed protocol clock", "getMonotonicTimeNSec" `isInfixOf` lbcNativeHs cell)
     , (cid ++ " timed protocol noinline", "{-# NOINLINE runOnce #-}" `isInfixOf` lbcNativeHs cell)
     , (cid ++ " timed protocol salt", "runOnce salt" `isInfixOf` lbcNativeHs cell)
     ]

-- | Bench corpus globals.
benchFacts :: [Check]
benchFacts =
  [ ("bench cell count == 39", length liveBenchCells == 39)
  , ("bench live names unique", length (nub (map lbcLiveName liveBenchCells)) == 39)
  , ("every bench cell resolves", all ((/= Nothing) . cellKernel) liveBenchCells)
  ]

-- | Per-kernel NoFib corpus checks (9 each).
nofibChecks :: LiveNofibKernel -> [Check]
nofibChecks kernel =
  let nm = lnkBenchmark kernel
  in [ (nm ++ " name field", lnkBenchmark kernel == nm)
     , (nm ++ " category non-empty", not (null (lnkCategory kernel)))
     , (nm ++ " live nofib prefix", "nofib:" `isPrefixOf` lnkLiveName kernel)
     , (nm ++ " kernel resolves", nofibKernelOf kernel /= Nothing)
     , (nm ++ " module Main", "module Main" `isInfixOf` lnkNativeHs kernel)
     , (nm ++ " has main", "main" `isInfixOf` lnkNativeHs kernel)
     , (nm ++ " byName roundtrip", nofibKernelByName nm == Just kernel)
     , (nm ++ " notes non-empty", not (null (lnkNotes kernel)))
     , (nm ++ " src substantial", length (lnkNativeHs kernel) > 100)
     , (nm ++ " timed protocol clock", "getMonotonicTimeNSec" `isInfixOf` lnkNativeHs kernel)
     , (nm ++ " timed protocol noinline", "{-# NOINLINE runOnce #-}" `isInfixOf` lnkNativeHs kernel)
     , (nm ++ " timed protocol salt", "runOnce salt" `isInfixOf` lnkNativeHs kernel)
     ]

-- | NoFib corpus globals.
nofibFacts :: [Check]
nofibFacts =
  [ ("nofib count == 12", length liveNofibKernels == 12)
  , ("nofib benchmarks unique", length (nub (map lnkBenchmark liveNofibKernels)) == 12)
  , ("byName miss", nofibKernelByName "no-such-benchmark" == Nothing)
  , ("all nofib resolve", all ((/= Nothing) . nofibKernelOf) liveNofibKernels)
  ]

-- | Sample legacy bench cell rendering.
sampleLegacy :: String
sampleLegacy =
  renderBenchCell "wasmgc_wasmtime47" (BenchMeasured "b" "v" 100.0 200.0 2.0 1.5 2.5 5) True

-- | Sample live bench cell rendering.
sampleLive :: String
sampleLive = renderBenchCellLive (BenchLiveCell
  { blcBenchmark = "fib"
  , blcVariant = "default"
  , blcMode = "warm-jit"
  , blcRuntime = "wasmgc_wasmtime47"
  , blcBlocks = 5
  , blcNativeBlocks = 5
  , blcJvmBlocks = 5
  , blcNativeMeanNs = 1000000.0
  , blcTargetMeanNs = 2500000.0
  , blcRatio = 2.5
  })

-- | Expected live bench rendering, byte for byte.
expectedLive :: String
expectedLive = "{\"benchmark\":\"fib\",\"variant\":\"default\",\"mode\":\"warm-jit\",\"runtime\":\"wasmgc_wasmtime47\",\"blocks\":5,\"native_blocks\":5,\"jvm_blocks\":5,\"native_mean_ns\":1000000.0,\"jvm_mean_ns\":2500000.0,\"ratio\":2.5,\"classification\":\"paired\",\"oracle_status\":\"ok\"}"

-- | Sample live NoFib rendering.
sampleNofibLive :: String
sampleNofibLive = renderNofibResultLive (NofibLiveResult
  { nlrBenchmark = "tak"
  , nlrCategory = "spectral"
  , nlrNativeMeanS = 1.5
  , nlrTargetMeanS = 3.0
  , nlrRatio = 2.0
  })

-- | Expected live NoFib rendering, byte for byte.
expectedNofibLive :: String
expectedNofibLive = "{\"benchmark\":\"tak\",\"category\":\"spectral\",\"ok\":true,\"status\":\"ok (byte-identical)\",\"native_mean_s\":1.5,\"jvm_mean_s\":3.0,\"ratio_jvm_native\":2.0}"

-- | JSON renderer checks.
jsonChecks :: [Check]
jsonChecks =
  [ ("legacy has benchmark", "\"benchmark\":\"b\"" `isInfixOf` sampleLegacy)
  , ("legacy has variant", "\"variant\":\"v\"" `isInfixOf` sampleLegacy)
  , ("legacy has mode warm", "\"mode\":\"warm\"" `isInfixOf` sampleLegacy)
  , ("legacy has runtime", "\"runtime\":\"wasmgc_wasmtime47\"" `isInfixOf` sampleLegacy)
  , ("legacy has blocks", "\"blocks\":5" `isInfixOf` sampleLegacy)
  , ("legacy has classification", "\"classification\":\"paired\"" `isInfixOf` sampleLegacy)
  , ("legacy has oracle_status", "\"oracle_status\":\"ok\"" `isInfixOf` sampleLegacy)
  , ("legacy has native_mean_ns", "\"native_mean_ns\":100.0" `isInfixOf` sampleLegacy)
  , ("legacy has target_mean_ns", "\"target_mean_ns\":200.0" `isInfixOf` sampleLegacy)
  , ("legacy has jvm_mean_ns", "\"jvm_mean_ns\":200.0" `isInfixOf` sampleLegacy)
  , ("legacy has ratio", "\"ratio\":2.0" `isInfixOf` sampleLegacy)
  , ("legacy has ci_lo", "\"ci_lo\":1.5" `isInfixOf` sampleLegacy)
  , ("legacy has ci_hi", "\"ci_hi\":2.5" `isInfixOf` sampleLegacy)
  , ("legacy cold mode", "\"mode\":\"cold\"" `isInfixOf`
      renderBenchCell "r" (BenchMeasured "b" "v" 1.0 2.0 3.0 4.0 5.0 6) False)
  , ("bench summary prefix", "{\"host\":\"h\",\"cells\":[" `isPrefixOf` renderBenchSummaryLive "h" ["{}"])
  , ("bench summary suffix", "]}" `isSuffixOf` renderBenchSummaryLive "h" ["{}"])
  , ("nofib legacy benchmark", "\"benchmark\":\"t\"" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib legacy category", "\"category\":\"c\"" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib legacy mode", "\"mode\":\"fast_opts\"" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib legacy status", "\"status\":\"ok (byte-identical)\"" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib legacy ok", "\"ok\":true" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib legacy byte_identical", "\"byte_identical\":true" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib legacy ratio", "\"ratio_jvm_native\":3.0" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib legacy native median", "\"native_ms_median\":1.0" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib legacy jvm median", "\"jvm_ms_median\":2.0" `isInfixOf`
      renderNofibResult (NofibMeasured "t" "c" 1.0 2.0 3.0))
  , ("nofib payload env", "\"environment\":{\"host\":\"h\"}" `isInfixOf`
      renderNofibPayload "h" ["{}"] [2.0])
  , ("nofib payload host", "\"host\":\"h\"" `isInfixOf` renderNofibPayload "h" ["{}"] [2.0])
  , ("nofib payload results", "\"results\":[{}]" `isInfixOf` renderNofibPayload "h" ["{}"] [2.0])
  , ("nofib payload summary", "\"summary\":" `isInfixOf` renderNofibPayload "h" ["{}"] [2.0])
  , ("live bench exact", sampleLive == expectedLive)
  , ("live bench key order", ordered sampleLive
      ["\"benchmark\"", "\"variant\"", "\"mode\"", "\"runtime\"", "\"blocks\""
      , "\"native_blocks\"", "\"jvm_blocks\"", "\"native_mean_ns\""
      , "\"jvm_mean_ns\"", "\"ratio\"", "\"classification\"", "\"oracle_status\""])
  , ("live bench NaN guard", "\"native_mean_ns\":0" `isInfixOf`
      renderBenchCellLive (BenchLiveCell "b" "v" "warm-jit" "r" 5 5 5 (0/0) 1.0 2.0))
  , ("live bench Inf guard", "\"jvm_mean_ns\":0" `isInfixOf`
      renderBenchCellLive (BenchLiveCell "b" "v" "cold-e2e" "r" 5 5 5 1.0 (1/0) 2.0))
  , ("live nofib exact", sampleNofibLive == expectedNofibLive)
  , ("live nofib key order", ordered sampleNofibLive
      ["\"benchmark\"", "\"category\"", "\"ok\"", "\"status\""
      , "\"native_mean_s\"", "\"jvm_mean_s\"", "\"ratio_jvm_native\""])
  , ("live bench summary exact", renderBenchSummaryLive "h" ["{\"a\":1}"]
      == "{\"host\":\"h\",\"cells\":[{\"a\":1}]}")
  , ("live nofib payload exact", renderNofibPayloadLive "h" ["{\"a\":1}"]
      == "{\"host\":\"h\",\"results\":[{\"a\":1}]}")
  , ("legacy summary runtime", "\"runtime\":\"r\"" `isInfixOf` renderBenchSummary "r" "h" ["{}"])
  , ("legacy summary host", "\"host\":\"h\"" `isInfixOf` renderBenchSummary "r" "h" ["{}"])
  , ("legacy summary cells", "\"cells\":[{}]" `isInfixOf` renderBenchSummary "r" "h" ["{}"])
  ]

-- | Multi-module pair checks.
multiChecks :: [Check]
multiChecks =
  let (lib, app) = multiModulePair
  in [ ("lib non-empty", not (BS.null lib))
     , ("app non-empty", not (BS.null app))
     , ("lib magic", magicOk lib)
     , ("app magic", magicOk app)
     , ("lib exports lib_add", hasSub lib "lib_add")
     , ("lib exports lib_square", hasSub lib "lib_square")
     , ("lib has no wasi import", not (hasSub lib "wasi_snapshot_preview1"))
     , ("lib has no memory export", not (memoryExported lib))
     , ("app imports lib_add", hasSub app "lib_add")
     , ("app has fd_write", hasSub app "fd_write")
     , ("app has wasi import", hasSub app "wasi_snapshot_preview1")
     , ("app memory exported", memoryExported app)
     ]

-- | Cross-module pairing and utility checks.
crossChecks :: [Check]
crossChecks =
  [ (nm ++ " paired", nm `elem` benchNames || nm `elem` nofibNames)
  | k <- allKernels
  , let nm = liveKernelProgramName k
  ]
  ++ [ ("kernelByProgramName miss", kernelByProgramName "no-such-program" == Nothing)
     , ("kernelByProgramName hit", kernelByProgramName "fib:default" == Just LKFib)
     , ("slugOf colon+slash", slugOf "a:b/c" == "a-b-c")
     , ("slugOf plain", slugOf "x2n1" == "x2n1")
     , ("parseLiveStdout ok", parseLiveStdout "41\n1\n2\n3\n4\n5\n" == Just ("41", [1, 2, 3, 4, 5]))
     , ("parseLiveStdout crlf", parseLiveStdout "41\r\n7\r\n8\r\n9\r\n10\r\n11\r\n" == Just ("41", [7, 8, 9, 10, 11]))
     , ("parseLiveStdout short", parseLiveStdout "x\n" == Nothing)
     , ("parseLiveStdout empty", parseLiveStdout "" == Nothing)
     , ("parseLiveStdout badnum", parseLiveStdout "a\nb\n2\n3\n4\n5\n" == Nothing)
     , ("meanDouble empty", meanDouble [] == 0)
     , ("meanDouble avg", meanDouble [1, 2, 3] == 2)
     ]
  where
    benchNames = map lbcLiveName liveBenchCells
    nofibNames = map lnkLiveName liveNofibKernels

-- | Byte-pattern helpers for opcode regression checks over raw binaries.
hasPat :: BS.ByteString -> [Word8] -> Bool
hasPat bs pat = BS.pack pat `BS.isInfixOf` bs

-- | Opcode regression checks (WO58c): exact byte windows distinguishing
-- each fixed kernel from its buggy revision. Presence pins the fixed
-- opcode; absence pins the removed buggy opcode where unambiguous.
regressionChecks :: [Check]
regressionChecks =
  [ ("collatz 3*n+1 mul present", hasPat (liveProgram LKCollatz) [0x42, 0x03, 0x7E])
  , ("word direct xor-set present", hasPat (liveProgram LKWordDirect) [0x85, 0x21, 0x01])
  , ("word direct xor-tee absent", not (hasPat (liveProgram LKWordDirect) [0x85, 0x22, 0x01]))
  , ("word wrapper step-set present", hasPat (liveProgram LKWordWrapper) [0x85, 0x21, 0x01])
  , ("word wrapper step-tee absent", not (hasPat (liveProgram LKWordWrapper) [0x85, 0x22, 0x01]))
  , ("rb reo result-store present", hasPat (liveProgram LKRbTree) [0x10, 0x07, 0x0B, 0x21, 0x05])
  , ("rb reo result-tee absent", not (hasPat (liveProgram LKRbTree) [0x10, 0x07, 0x0B, 0x22, 0x05]))
  , ("byte first-diff ne present", hasPat (liveProgram LKByteFirstDiff) [0x2D, 0x00, 0x00, 0x47])
  , ("byte first-diff eq absent", not (hasPat (liveProgram LKByteFirstDiff) [0x2D, 0x00, 0x00, 0x46]))
  , ("byte last-diff ne present", hasPat (liveProgram LKByteLastDiff) [0x2D, 0x00, 0x00, 0x47])
  , ("byte last-diff eq absent", not (hasPat (liveProgram LKByteLastDiff) [0x2D, 0x00, 0x00, 0x46]))
  , ("nofib primes rem present", hasPat (liveProgram LKNPrimes) [0x20, 0x00, 0x20, 0x03, 0x70, 0x45])
  , ("nofib primes div absent", not (hasPat (liveProgram LKNPrimes) [0x20, 0x00, 0x20, 0x03, 0x6E, 0x45]))
  , ("wheel mark bound 50001", hasPat (liveProgram LKWheelSieve) [0x20, 0x01, 0x41, 0xD1, 0x86, 0x03])
  , ("bernoulli choose div present", hasPat (liveProgram LKBernoulli) [0x20, 0x02, 0xAD, 0x20, 0x07, 0x7F, 0x7F, 0x7E])
  , ("bernoulli choose sub absent", not (hasPat (liveProgram LKBernoulli) [0x20, 0x02, 0xAD, 0x20, 0x07, 0x7D, 0x7D, 0x7E]))
  , ("bernoulli reduce div present", hasPat (liveProgram LKBernoulli) [0x20, 0x05, 0x20, 0x07, 0x7F, 0x21, 0x05])
  , ("bernoulli reduce sub absent", not (hasPat (liveProgram LKBernoulli) [0x20, 0x05, 0x20, 0x07, 0x7D, 0x21, 0x05]))
  , ("bernoulli choose mul absent", not (hasPat (liveProgram LKBernoulli) [0x20, 0x02, 0xAD, 0x20, 0x07, 0x7D, 0x7E, 0x7E]))
  , ("carry old-operand present", hasPat (liveProgram LKCarryOverflow) [0x20, 0x02, 0x20, 0x04, 0x54])
  , ("carry clobbered-operand absent", not (hasPat (liveProgram LKCarryOverflow) [0x20, 0x02, 0x20, 0x00, 0x54]))
  , ("exp3_8 8e6 bound present", hasPat (liveProgram LKExp3_8) [0x41, 0x80, 0xA4, 0xE8, 0x03])
  , ("divmod operand rem present", hasPat (liveProgram LKDivMod) [0x42, 0x80, 0x89, 0xFA, 0x00, 0x81])
  , ("divmod operand div absent", not (hasPat (liveProgram LKDivMod) [0x42, 0x80, 0x89, 0xFA, 0x00, 0x7F]))
  , ("sieve trial-division rem present", hasPat (liveProgram LKThunkSieve) [0x6F, 0x45, 0x04])
  , ("bytebuilder array.new_default present", hasPat (liveProgram LKByteBuilder) [0xFB, 0x07])
  , ("bytebuilder array.copy present", hasPat (liveProgram LKByteBuilder) [0xFB, 0x11, 0x05, 0x05])
  , ("bytebuilder array.get_u present", hasPat (liveProgram LKByteBuilder) [0xFB, 0x0D])
  , ("bytebuilder linear arena absent", not (hasPat (liveProgram LKByteBuilder) [0x41, 0x80, 0x80, 0x04]))
  , ("excsync seed depth present", hasPat (liveProgram LKExcSync) [0x42, 0x20, 0x81, 0x42, 0x30])
  , ("excsync const depth absent", not (hasPat (liveProgram LKExcSync) [0x42, 0x00, 0x42, 0x40, 0x10, 0x05]))
  , ("divmod result rem present", hasPat (liveProgram LKDivMod) [0x20, 0x00, 0x20, 0x02, 0x20, 0x03, 0x81])
  , ("rb header clear of arena", hasPat (liveProgram LKRbTree) [0x41, 0x80, 0x80, 0x07])
  , ("rb header overlap absent", not (hasPat (liveProgram LKRbTree) [0x41, 0x80, 0x80, 0x06]))
  , ("rb header key is -inf", hasPat (liveProgram LKRbTree) [0x42, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x7F])
  -- WO67e: the bignum @show@ zero-scan clears its done flag in the
  -- @then@ branch (nonzero limb observed) and leaves the @else@ empty;
  -- the inverted revision validated but looped forever once every
  -- remaining limb read zero.
  , ("bignum show zero-scan then-clears present", hasPat (liveProgram LKBignumShow) [0x04, 0x40, 0x41, 0x00, 0x21, 0x04, 0x0B])
  , ("bignum show zero-scan else-clears absent", not (hasPat (liveProgram LKBignumShow) [0x04, 0x40, 0x05, 0x41, 0x00, 0x21, 0x04, 0x0B]))
  ]

-- | Flag-scoping checks (WO58e): general bench/NoFib runs carry no
-- stack cap; only the explicit return_call proof caps the stack.
flagChecks :: [Check]
flagChecks =
  let cfg = defaultLiveConfig "flag-probe"
      general = wasmFeatureArgs cfg
      capped = wasmFeatureArgsCapped cfg
  in [ ("general flags carry tail-call", any ("tail-call=y" `isInfixOf`) general)
     , ("general flags omit stack cap", not (any ("max-wasm-stack" `isInfixOf`) general))
     , ("capped flags carry 64k cap", "max-wasm-stack=65536" `elem` capped)
     , ("capped flags keep tail-call", any ("tail-call=y" `isInfixOf`) capped)
     ]

-- | All checks.
allChecks :: [Check]
allChecks = concat
  [ kernelChecks
  , emitterFacts
  , flagChecks
  , concatMap cellChecks liveBenchCells
  , benchFacts
  , concatMap nofibChecks liveNofibKernels
  , nofibFacts
  , jsonChecks
  , multiChecks
  , crossChecks
  , regressionChecks
  ]

-- | Entry point: report totals, list failures, exit accordingly.
main :: IO ()
main = do
  let total = length allChecks
      bad = [ name | (name, ok) <- allChecks, not ok ]
  putStrLn ("checks: " ++ show total ++ ", failures: " ++ show (length bad))
  mapM_ (hPutStrLn stderr . ("FAIL: " ++)) bad
  if null bad then exitSuccess else exitFailure
