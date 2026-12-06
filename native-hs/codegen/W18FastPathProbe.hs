-- SPDX-License-Identifier: Apache-2.0
-- | Wave 18 Track W18-2a fast-path and warm-daemon probe.
-- Exercises, in one process, the writer emission of
-- @ApplyBootstrap@ @invokedynamic@ (with a valid @BootstrapMethods@
-- class attribute), @b\<N\>$direct@\/@b\<N\>$pure@ siblings, @lreturn@
-- word returns, constructor code with zero @Thunk@ references, the
-- bounded content-addressed artifact cache (memory hit, bounds, disk
-- spill), the artifact-key engine, and the persistent worker pool.
-- Built with the @native-classfile-writer-check-build@ closure plus
-- this file; prints @PASS@ lines and @W18-FASTPATH-PROBE-DONE@.
--
-- Note [B3 W18 Probe Perf]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~
--  Byte-scanning helpers below are O(N) single-pass over strict
--  'BS.ByteString': 'containsAscii' packs the needle once and uses
--  'BS.isInfixOf' (replacing @isInfixOf@ over an unpacked @[Word8]@
--  intermediate list), and 'countByte' is 'BS.count' (replacing
--  @length . filter@ over an unpacked list). Emitted-bytes assertions
--  are byte-identical to the naive scans.
--  See Note [B3 W18 Probe Perf].
module Main (main) where

import qualified Data.ByteString as BS
import Control.Concurrent (threadDelay)
import Control.Monad (forM_, replicateM_)
import qualified Data.Map.Strict as Map
import Data.Word (Word8)
import GHC.Clock (getMonotonicTimeNSec)
import qualified LinkMetadata as LM
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import ClassFileWriter (ModuleCodeSpec (..), writeModuleCodeClass)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  , encodeFinishedMethod
  , parseFinishedMethod
  )
import PureCompilerDaemon
  ( insertJarCache
  , jarCacheKey
  , jarCacheKeyWithExe
  , jarCacheMaxBytes
  , jarCacheMaxEntries
  , jarCacheStats
  , lookupJarCache
  , newJarCache
  , newWorkerPool
  , closeWorkerPool
  , requestWorkerLine
  , resolveStage2WorkerExe
  , stage2WorkerRequest
  , workerPoolIdleCount
  , withPooledWorker
  )
import PureSourceToJar
  ( jstgArtifactKey
  , moduleArtifactDiskPath
  , readModuleArtifactDisk
  , writeModuleArtifactDisk
  )

assert :: String -> Bool -> IO ()
assert label True = putStrLn ("PASS " ++ label)
assert label False = do
  hPutStrLn stderr ("FAIL " ++ label)
  exitFailure

expectRight :: String -> Either String a -> IO a
expectRight label (Right val) = do
  putStrLn ("PASS " ++ label)
  return val
expectRight label (Left why) = do
  hPutStrLn stderr ("FAIL " ++ label ++ ": " ++ why)
  exitFailure

expectLeft :: String -> Either String a -> IO ()
expectLeft label (Left _) = putStrLn ("PASS " ++ label)
expectLeft label (Right _) = do
  hPutStrLn stderr ("FAIL (unexpected pass) " ++ label)
  exitFailure

vIdent :: LM.Identity
vIdent = LM.Identity "binding" "main" "W18Probe" "w18" "v" Nothing Nothing

mkMethod :: String -> String -> String -> Int -> Int -> [FinishedOp] -> FinishedMethod
mkMethod cls name desc idx maxLocals code =
  FinishedMethod
    { fmBinding = vIdent
    , fmOwner = cls
    , fmName = name
    , fmDescriptor = desc
    , fmDocHash = replicate 64 'a'
    , fmSrcHash = replicate 64 'b'
    , fmMaxLocals = maxLocals
    , fmInfos = [MethodInfo idx Function name 0 0 0 0 0 False]
    , fmCode = code
    }

mkBase :: String -> Int -> String -> [FinishedOp] -> Int -> FinishedMethod
mkBase cls idx name code maxLocals =
  mkMethod cls name "(Lghcjvm/rts/Fiber;)I" idx maxLocals code

probeClass :: String
probeClass = "hs/main/W18Probe"

specOf :: [FinishedMethod] -> ModuleCodeSpec
specOf methods = ModuleCodeSpec probeClass methods Map.empty [] []

-- | Single-pass needle search over emitted bytes.
-- See Note [B3 W18 Probe Perf].
containsAscii :: String -> BS.ByteString -> Bool
containsAscii needle haystack =
  BS.pack (map (fromIntegral . fromEnum) needle) `BS.isInfixOf` haystack

-- | Single-pass opcode tally over emitted bytes.
-- See Note [B3 W18 Probe Perf].
countByte :: Word8 -> BS.ByteString -> Int
countByte = BS.count

main :: IO ()
main = do
  -- 1. $direct sibling emission.
  let base1 = mkBase probeClass 1 "b1" [FLdcInt 7, FIReturn] 2
      sib1 = mkMethod probeClass "b1$direct" "(Lghcjvm/rts/Fiber;J)I" 1 4
        [FLoadWord 2, FL2I, FIReturn]
  bytesDirect <- expectRight "direct-emit" (writeModuleCodeClass (specOf [base1, sib1]))
  assert "direct-name" (containsAscii "b1$direct" bytesDirect)
  assert "direct-no-bsm" (not (containsAscii "BootstrapMethods" bytesDirect))
  bytesDirect2 <- expectRight "direct-emit-2" (writeModuleCodeClass (specOf [base1, sib1]))
  assert "direct-deterministic" (bytesDirect == bytesDirect2)
  -- 2. invokedynamic emission with BootstrapMethods.
  let base2 = mkBase probeClass 2 "b2"
        [ FLoadRef 1, FLoadRef 1, FLdcLong 3
        , FInvokeDynamic "bootstrapWord" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
        , FIReturn
        ] 2
  bytesIndy <- expectRight "indy-emit" (writeModuleCodeClass (specOf [base2]))
  assert "indy-bsm-attr" (containsAscii "BootstrapMethods" bytesIndy)
  assert "indy-owner" (containsAscii "ApplyBootstrap" bytesIndy)
  assert "indy-bsm" (containsAscii "bootstrapWord" bytesIndy)
  assert "indy-site" (containsAscii "applyWord" bytesIndy)
  assert "indy-opcode" (countByte 0xba bytesIndy >= 1)
  bytesIndy2 <- expectRight "indy-emit-2" (writeModuleCodeClass (specOf [base2]))
  assert "indy-deterministic" (bytesIndy == bytesIndy2)
  -- 2b. ImportBootstrap emission for known cross-module $direct calls
  -- (ADR 0012 §1c): the BootstrapMethods entry carries the callee
  -- coordinates plus arity, and the site names runDirect with the
  -- scalar lane descriptor.
  let base2b = mkBase probeClass 8 "b8"
        [ FLoadRef 1, FLoadRef 1, FLoadRef 1
        , FImportDynamic "base" "GHC.Base" "map" 2 "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
        , FIReturn
        ] 2
  bytesImport <- expectRight "import-emit" (writeModuleCodeClass (specOf [base2b]))
  assert "import-bsm-attr" (containsAscii "BootstrapMethods" bytesImport)
  assert "import-owner" (containsAscii "ImportBootstrap" bytesImport)
  assert "import-linkage" (containsAscii "MethodHandles$Lookup" bytesImport)
  assert "import-coords" (containsAscii "GHC.Base" bytesImport)
  assert "import-unit" (containsAscii "base" bytesImport)
  assert "import-site" (containsAscii "runDirect" bytesImport)
  assert "import-desc" (containsAscii "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" bytesImport)
  assert "import-opcode" (countByte 0xba bytesImport >= 1)
  bytesImport2 <- expectRight "import-emit-2" (writeModuleCodeClass (specOf [base2b]))
  assert "import-deterministic" (bytesImport == bytesImport2)
  -- 2c. Mixed module: Apply entries keep their slots ahead of the
  -- Import entries in the one BootstrapMethods table.
  let mixApply = mkBase probeClass 12 "b12"
        [ FLoadRef 1, FLoadRef 1, FLdcLong 3
        , FInvokeDynamic "bootstrapWord" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
        , FIReturn
        ] 2
      mixImport = mkBase probeClass 13 "b13"
        [ FLoadRef 1, FLoadRef 1, FLoadRef 1
        , FImportDynamic "base" "GHC.Base" "map" 2 "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
        , FIReturn
        ] 2
  bytesMixed <- expectRight "import-mixed-emit" (writeModuleCodeClass (specOf [mixApply, mixImport]))
  assert "import-mixed-apply" (containsAscii "ApplyBootstrap" bytesMixed)
  assert "import-mixed-import" (containsAscii "ImportBootstrap" bytesMixed)
  assert "import-mixed-opcodes" (countByte 0xba bytesMixed >= 2)
  bytesMixed2 <- expectRight "import-mixed-emit-2" (writeModuleCodeClass (specOf [mixApply, mixImport]))
  assert "import-mixed-deterministic" (bytesMixed == bytesMixed2)
  -- 3. $pure word and reference siblings.
  let base3 = mkBase probeClass 3 "b3" [FLdcInt 1, FIReturn] 2
      pureW = mkMethod probeClass "b3$pure" "(Lghcjvm/rts/Fiber;J)J" 3 4
        [FLoadWord 2, FLReturn]
      pureR = mkMethod probeClass "b3$pureref" "(Lghcjvm/rts/Fiber;J)Ljava/lang/Object;" 3 4
        [FLoadRef 1, FAReturn]
  -- Note: b3$pureref is a base-shaped name with a non-base
  -- descriptor, so it must refuse.
  expectLeft "suffix-name-desc-refused"
    (writeModuleCodeClass (specOf [base3, pureR]))
  bytesPure <- expectRight "pure-emit" (writeModuleCodeClass (specOf [base3, pureW]))
  assert "pure-name" (containsAscii "b3$pure" bytesPure)
  -- 4. Negatives.
  let badIndy = mkBase probeClass 4 "b4"
        [FLoadRef 1, FInvokeDynamic "bootstrapEvil" "applyEvil" "(Lghcjvm/rts/Fiber;)I", FIReturn] 2
  expectLeft "indy-bad-bootstrap" (writeModuleCodeClass (specOf [badIndy]))
  let badCoords = mkBase probeClass 9 "b9"
        [FLoadRef 1, FImportDynamic "" "GHC.Base" "map" 2 "(Lghcjvm/rts/Fiber;)I", FIReturn] 2
  expectLeft "import-bad-coords" (writeModuleCodeClass (specOf [badCoords]))
  let badDesc = mkBase probeClass 10 "b10"
        [ FLoadRef 1, FLoadRef 1, FLoadRef 1, FLoadRef 1, FLoadRef 1
        , FImportDynamic "base" "GHC.Base" "map" 2 "(Lghcjvm/rts/Fiber;JJJJ)I"
        , FIReturn
        ] 2
  expectLeft "import-bad-desc" (writeModuleCodeClass (specOf [badDesc]))
  let badArity = mkBase probeClass 11 "b11"
        [FLoadRef 1, FImportDynamic "base" "GHC.Base" "map" (-1) "(Lghcjvm/rts/Fiber;)I", FIReturn] 2
  expectLeft "import-bad-arity" (writeModuleCodeClass (specOf [badArity]))
  let badArityHuge = mkBase probeClass 14 "b14"
        [FLoadRef 1, FImportDynamic "base" "GHC.Base" "map" 256 "(Lghcjvm/rts/Fiber;)I", FIReturn] 2
  expectLeft "import-bad-arity-huge" (writeModuleCodeClass (specOf [badArityHuge]))
  let orphan = mkMethod probeClass "b9$direct" "(Lghcjvm/rts/Fiber;J)I" 9 4
        [FLoadWord 2, FL2I, FIReturn]
  expectLeft "direct-orphan" (writeModuleCodeClass (specOf [orphan]))
  let wide = mkMethod probeClass "b5$direct" "(Lghcjvm/rts/Fiber;JJJJ)I" 5 6
        [FLoadWord 2, FL2I, FIReturn]
      base5 = mkBase probeClass 5 "b5" [FLdcInt 0, FIReturn] 2
  expectLeft "direct-too-wide" (writeModuleCodeClass (specOf [base5, wide]))
  let pureWide = mkMethod probeClass "b6$pure" "(Lghcjvm/rts/Fiber;JJJJJJJ)J" 6 9
        [FLoadWord 2, FLReturn]
      base6 = mkBase probeClass 6 "b6" [FLdcInt 0, FIReturn] 2
  expectLeft "pure-too-wide" (writeModuleCodeClass (specOf [base6, pureWide]))
  -- 5. Optimistic constructor shape: zero Thunk references.
  let conMethod = mkBase probeClass 7 "b7" [FNew "ghcjvm/rts/Con", FPop, FLdcInt 1, FIReturn] 2
  bytesCon <- expectRight "con-emit" (writeModuleCodeClass (specOf [conMethod]))
  assert "con-no-thunk" (not (containsAscii "Thunk" bytesCon))
  assert "con-ctor" (containsAscii "ghcjvm/rts/Con" bytesCon)
  -- Optional class-file dump for javap legs (W18_PROBE_OUTDIR).
  mOutDir <- lookupEnv "W18_PROBE_OUTDIR"
  case mOutDir of
    Just dir | not (null dir) -> do
      createDirectoryIfMissing True dir
      BS.writeFile (dir </> "W18Direct.class") bytesDirect
      BS.writeFile (dir </> "W18Indy.class") bytesIndy
      BS.writeFile (dir </> "W18Import.class") bytesImport
      BS.writeFile (dir </> "W18Mixed.class") bytesMixed
      BS.writeFile (dir </> "W18Pure.class") bytesPure
      BS.writeFile (dir </> "W18Con.class") bytesCon
      putStrLn "PASS probe-outdir"
    _ -> return ()
  -- 6. Carrier round-trip of the new ops.
  case parseFinishedMethod (encodeFinishedMethod sib1) of
    Left why -> do
      hPutStrLn stderr ("FAIL carrier-roundtrip: " ++ why)
      exitFailure
    Right back -> assert "carrier-roundtrip" (back == sib1)
  case parseFinishedMethod (encodeFinishedMethod base2b) of
    Left why -> do
      hPutStrLn stderr ("FAIL carrier-roundtrip-import: " ++ why)
      exitFailure
    Right back -> assert "carrier-roundtrip-import" (back == base2b)
  case parseFinishedMethod (encodeFinishedMethod pureW) of
    Left why -> do
      hPutStrLn stderr ("FAIL carrier-roundtrip-lreturn: " ++ why)
      exitFailure
    Right back -> assert "carrier-roundtrip-lreturn" (back == pureW)
  -- 7. Warm cache: bounds, determinism, hit, miss, timing.
  assert "cache-bounds" (jarCacheMaxEntries == 256 && jarCacheMaxBytes == 128 * 1024 * 1024)
  k1 <- jarCacheKey "c1" "/work" ["-O1", "A.jstg"] (BS.pack [1, 2, 3])
  k1b <- jarCacheKey "c1" "/work" ["-O1", "A.jstg"] (BS.pack [1, 2, 3])
  k2 <- jarCacheKey "c1" "/work" ["-O1", "A.jstg"] (BS.pack [1, 2, 4])
  k3 <- jarCacheKey "c1" "/other" ["-O1", "A.jstg"] (BS.pack [1, 2, 3])
  assert "cache-key-deterministic" (k1 == k1b)
  assert "cache-key-bytes" (k1 /= k2)
  assert "cache-key-cwd" (k1 /= k3)
  assert "cache-key-hex" (length k1 == 32 && all (`elem` "0123456789abcdef") k1)
  -- 7b. The key tracks input file bytes and toolchain bytes at the
  -- same path: editing either immediately changes the key (B2).
  tmpKey <- getTemporaryDirectory
  let keyDir = tmpKey </> "w18-cachekey-probe"
  createDirectoryIfMissing True keyDir
  let jstgPath = keyDir </> "M.jstg"
      fakeExe = keyDir </> "fake-ghc"
  BS.writeFile jstgPath (BS.pack [1, 2, 3])
  BS.writeFile fakeExe (BS.pack [10, 20, 30])
  kk1 <- jarCacheKeyWithExe fakeExe "c1" keyDir ["-O1", jstgPath] BS.empty
  kk1b <- jarCacheKeyWithExe fakeExe "c1" keyDir ["-O1", jstgPath] BS.empty
  assert "cachekey-input-deterministic" (kk1 == kk1b)
  BS.writeFile jstgPath (BS.pack [1, 2, 4])
  kk2 <- jarCacheKeyWithExe fakeExe "c1" keyDir ["-O1", jstgPath] BS.empty
  assert "cachekey-input-bytes" (kk1 /= kk2)
  BS.writeFile fakeExe (BS.pack [10, 20, 31, 40])
  kk3 <- jarCacheKeyWithExe fakeExe "c1" keyDir ["-O1", jstgPath] BS.empty
  assert "cachekey-exe-bytes" (kk2 /= kk3)
  cache <- newJarCache Nothing
  miss0 <- lookupJarCache cache k1
  assert "cache-miss" (miss0 == Nothing)
  insertJarCache cache k1 0 (BS.pack [9, 9]) BS.empty
  hit1 <- lookupJarCache cache k1
  assert "cache-hit" (hit1 == Just (0, BS.pack [9, 9], BS.empty))
  (entries, nbytes, hits) <- jarCacheStats cache
  assert "cache-stats" (entries == 1 && nbytes == 2 && hits == 1)
  t0 <- getMonotonicTimeNSec
  replicateM_ 1000 (lookupJarCache cache k1)
  t1 <- getMonotonicTimeNSec
  assert "cache-fast" (t1 - t0 < 1000000000)
  -- LRU eviction: 300 small entries keep at most 256.
  forM_ [0 .. 299 :: Int] $ \i ->
    insertJarCache cache ("k" ++ show i) 0 (BS.singleton (fromIntegral i)) BS.empty
  (entries2, _, _) <- jarCacheStats cache
  assert "cache-bounded" (entries2 <= 256)
  -- 8. Artifact engine: key shape and disk round-trip.
  let a1 = jstgArtifactKey "v1" ["-O1"] (BS.pack [4, 5, 6])
      a1b = jstgArtifactKey "v1" ["-O1"] (BS.pack [4, 5, 6])
      a2 = jstgArtifactKey "v1" ["-O2"] (BS.pack [4, 5, 6])
  assert "artifact-key" (a1 == a1b && a1 /= a2 && length a1 == 32)
  tmp <- getTemporaryDirectory
  let artDir = tmp </> "w18-artifact-probe"
  createDirectoryIfMissing True artDir
  writeModuleArtifactDisk artDir a1 (BS.pack [7, 7, 7])
  mArt <- readModuleArtifactDisk artDir a1
  assert "artifact-disk" (mArt == Just (BS.pack [7, 7, 7]))
  mArtMissing <- readModuleArtifactDisk artDir "deadbeef"
  assert "artifact-disk-miss" (mArtMissing == Nothing)
  assert "artifact-path" (moduleArtifactDiskPath artDir a1 == artDir </> ("w18-artifact-" ++ a1 ++ ".jar"))
  -- 9. Worker pool over /bin/cat: echo, reuse, close.
  pool <- newWorkerPool "/bin/cat" [] 1
  r1 <- requestWorkerLine pool "hello-w18"
  assert "worker-echo" (r1 == Right "hello-w18")
  r2 <- requestWorkerLine pool "second-line"
  assert "worker-echo-2" (r2 == Right "second-line")
  idle1 <- workerPoolIdleCount pool
  assert "worker-reuse" (idle1 == 1)
  withRes <- withPooledWorker pool (\_hin _hout -> return (Right True))
  assert "worker-with" (withRes == Right True)
  closeWorkerPool pool
  idle2 <- workerPoolIdleCount pool
  assert "worker-close" (idle2 == 0)
  -- 10. Stage-2 request recognition: the strict total parser (B1)
  -- accepts only @--jar@/@-o@ plus an optional explicit @-O1@ with
  -- positional @.jstg@ inputs, and declines every other flag so a
  -- flag-carrying request falls through to full-argv compilation.
  assert "stage2-ok"
    (stage2WorkerRequest "/cwd" ["-o", "out.jar", "A.jstg.json"] BS.empty
      == Just ("/cwd/out.jar", ["/cwd/A.jstg.json"]))
  assert "stage2-jar"
    (stage2WorkerRequest "/cwd" ["--jar", "out.jar", "a.jstg.json"] BS.empty
      == Just ("/cwd/out.jar", ["/cwd/a.jstg.json"]))
  assert "stage2-jar-o1"
    (stage2WorkerRequest "/cwd" ["-O1", "--jar", "out.jar", "a.jstg.json"] BS.empty
      == Just ("/cwd/out.jar", ["/cwd/a.jstg.json"]))
  assert "stage2-reject-o2"
    (stage2WorkerRequest "/cwd" ["-O2", "--jar", "out.jar", "a.jstg.json"] BS.empty == Nothing)
  assert "stage2-reject-prune"
    (stage2WorkerRequest "/cwd" ["--prune", "--jar", "out.jar", "a.jstg.json"] BS.empty == Nothing)
  assert "stage2-reject-reporoot"
    (stage2WorkerRequest "/cwd" ["--repo-root", "/x", "--jar", "out.jar", "a.jstg.json"] BS.empty == Nothing)
  assert "stage2-stdin" (stage2WorkerRequest "/cwd" ["-o", "out.jar", "A.jstg"] (BS.pack [1]) == Nothing)
  assert "stage2-no-out" (stage2WorkerRequest "/cwd" ["A.jstg"] BS.empty == Nothing)
  assert "stage2-hs" (stage2WorkerRequest "/cwd" ["-o", "out.jar", "A.hs"] BS.empty == Nothing)
  oldExe <- lookupEnv "GHC_JVM_STAGE2_WORKER_EXE"
  unsetEnv "GHC_JVM_STAGE2_WORKER_EXE"
  noExe <- resolveStage2WorkerExe
  assert "stage2-env-absent" (noExe == Nothing)
  setEnv "GHC_JVM_STAGE2_WORKER_EXE" "/bin/cat"
  gotExe <- resolveStage2WorkerExe
  assert "stage2-env-present" (gotExe == Just "/bin/cat")
  case oldExe of
    Just v -> setEnv "GHC_JVM_STAGE2_WORKER_EXE" v
    Nothing -> unsetEnv "GHC_JVM_STAGE2_WORKER_EXE"
  -- 11. Give /bin/cat workers a breath before exit.
  threadDelay 100000
  putStrLn "W18-FASTPATH-PROBE-DONE"
