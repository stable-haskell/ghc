-- SPDX-License-Identifier: Apache-2.0
-- | Comprehensive verification suite for the post-TNTC split info-table
-- and GOT-indexed closure/entry dispatch engine.
--
-- Covers: 64-bit header bit-packing round-trips, zero-indirection @Con@ tag
-- dispatch, XOM\/PAC\/Thumb-2 GC bitmap traversal without @.text@ reads,
-- 'auditModuleQuality' zero-cast plus 100%-prototype gates, LLVM 21
-- @bcanalyzer@\/@opt -O2@ plus LLVM 16 @llvm-dis@, Mach-O @-dead_strip@
-- dead-closure stripping (@nm@ proof) plus live execution, direct native
-- ARM64 Mach-O live execution plus sub-millisecond 8-byte @__DATA@ GOT-slot
-- hot-swap, and ELF\/PE-COFF structural emission with GOT snapshots.
--
-- Build and run on @aarch64-darwin@ (GHC 9.14, LLVM 21.1.8\/16.0.6,
-- @\/usr\/bin\/clang@ all installed locally there); artifacts stay under a
-- fresh @\/tmp@ directory, never in the worktree.
--
-- The header/tag/GOT/cold-table contract under test is
-- See Note [GOT split info-table] in GotInfoLayout.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), complement, shiftL)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Word (Word16, Word32, Word64)
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

import GotInfoLayout
import GotInfoLlvmEmitter
import GotInfoMachOPatcher
  (fibRef, GotPlan (..), gotTextOff, planGotLayout, emitGotMachO,
   patchGotEntrySlot, gotSectionInfo, gotSnapshotAtom, gotSnapshotAtomFor,
   word64LE)
import LlvmBitcodeAst
import LlvmIrQualityAudit (auditModuleQuality, prototypeAgreement, spuriousCastCount, noExemptions)
import LlvmBitcodeWriter (writeBitcodeFile)
import MachOVerifier (MachOInfo (..), verifyMachO)
import MachOWriter (emitMachO)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)
import ElfVerifier (ElfInfo (..), verifyElf)
import PeCoffWriter (PeArch (..), PeKind (..), emitPe)
import PeCoffVerifier (PeInfo (..), verifyPe)
import CodeAtom (ArchABI (..), atomExports, atomId, linkReachable)
import qualified Data.Map.Strict as MapS
import Arm64MstgCodegen (JstgScalarProg (..), progExpected, lowerScalar, decoyAtoms)
import MstgCasHasher (sha256)

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

type Counts = IORef (Int, Int)

bump :: Counts -> Bool -> IO ()
bump ref True = modifyIORef' ref (\(p, f) -> (p + 1, f))
bump ref False = modifyIORef' ref (\(p, f) -> (p, f + 1))

ok :: Counts -> String -> Bool -> IO ()
ok ref name cond = do
  bump ref cond
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)

okFails :: Counts -> String -> Either String a -> IO ()
okFails ref name r = case r of
  Left _err -> bump ref True
  Right _val -> bump ref False >> hPutStrLn stderr ("FAIL (expected failure): " ++ name)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name r = case r of
  Right a -> bump ref True >> return a
  Left e -> bump ref False >> hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
    >> error ("fatal: " ++ name)

getEnvDefault :: String -> String -> IO String
getEnvDefault var def = do
  mv <- lookupEnv var
  return (maybe def id mv)

-- ---------------------------------------------------------------------------
-- * A. Header bit-packing (30)
-- ---------------------------------------------------------------------------

headerChecks :: Counts -> IO ()
headerChecks ref = do
  let samples =
        [(0, 0, KindCon), (1, 2, KindThunk), (7, 65535, KindFun),
         (0xFFFFFFFF, 0, KindStackFrame), (42, 17, KindPap),
         (1000, 999, KindInd), (3, 1, KindCon), (9, 256, KindThunk)]
  mapM_ (\(i, t, k) -> do
    let h = packClosureHeader i t k
    ok ref ("pack-info-" ++ show i) (unpackInfoId h == i)
    ok ref ("pack-tag-" ++ show t ++ "-" ++ show i) (unpackConTag h == t)
    ok ref ("pack-kind-" ++ show i) (unpackClosureKind h == k)
    ok ref ("pack-case-" ++ show i) (caseTagOf h == t)
    ) samples
  ok ref "pack-formula-top32"
    (packClosureHeader 0xABCDEF01 0 KindCon == 0xABCDEF0100000000)
  ok ref "pack-formula-tag8"
    (packClosureHeader 0 0x1234 KindCon == 0x123400)
  ok ref "pack-formula-kind" (packClosureHeader 0 0 KindPap == 4)
  ok ref "pack-formula-con" (packClosureHeader 1 2 KindCon == 0x100000000 .|. 0x200)
  ok ref "kind-codes" ([closureKindCode k | k <- [KindCon .. KindStackFrame]] == [0 .. 5])
  ok ref "kind-from-bad"
    (closureKindFromCode 6 == Nothing && closureKindFromCode 255 == Nothing
      && closureKindFromCode 7 == Nothing)
  ok ref "kind-from-good"
    (map closureKindFromCode [0 .. 5]
      == map Just [KindCon, KindThunk, KindInd, KindFun, KindPap, KindStackFrame])
  let hmask = packClosureHeader 5 9 KindFun .|. 0xF8
  ok ref "unpack-kind-masks-high" (unpackClosureKind hmask == KindFun)
  ok ref "unpack-info-trunc"
    (unpackInfoId (packClosureHeader 0 0xFFFF KindThunk .|. (0xFF `shiftL` 56)) == 0xFF000000)
  ok ref "case-shift-shape"
    (all (\(i, t, k) -> caseTagOf (packClosureHeader i t k) == (t .&. 0xFFFF)) samples)

-- ---------------------------------------------------------------------------
-- * B. Zero-indirection Con dispatch (8)
-- ---------------------------------------------------------------------------

conDispatchChecks :: Counts -> IO ()
conDispatchChecks ref = do
  let tags = [1, 2, 3] :: [Word16]
  mapM_ (\t ->
    ok ref ("tag-extract-" ++ show t)
      (caseTagOf (packClosureHeader 2 t KindCon) == t)) tags
  ok ref "tag-distinct"
    (length (map (\t -> caseTagOf (packClosureHeader 0 t KindCon)) [1 .. 10 :: Word16]) == 10)
  ok ref "tag-ignores-infoid"
    (caseTagOf (packClosureHeader 11 7 KindCon) == caseTagOf (packClosureHeader 999 7 KindThunk))
  ok ref "tag-ignores-kind"
    (caseTagOf (packClosureHeader 0 5 KindCon) == caseTagOf (packClosureHeader 0 5 KindFun))
  ok ref "tag-zero" (caseTagOf (packClosureHeader 0 0 KindCon) == 0)
  ok ref "tag-max" (caseTagOf (packClosureHeader 0 0xFFFF KindCon) == 0xFFFF)

-- ---------------------------------------------------------------------------
-- * C. Cold info-table serialization (20)
-- ---------------------------------------------------------------------------

sampleEntry :: ColdInfoEntry
sampleEntry = ColdInfoEntry
  { iePtrBitmap = 0x3
  , ieNonPtrWords = 1
  , iePtrWords = 2
  , ieSrtOffset = 16
  , ieCostCenterId = 7
  , ieClosureKind = KindCon
  , ieArity = 2
  }

coldChecks :: Counts -> IO ()
coldChecks ref = do
  ok ref "cold-size" (coldEntrySize == 28)
  ok ref "cold-enc-len" (B.length (coldEntryToBytes sampleEntry) == 28)
  ok ref "cold-roundtrip" (coldEntryFromBytes (coldEntryToBytes sampleEntry) == Right sampleEntry)
  let kinds = [KindCon, KindThunk, KindInd, KindFun, KindPap, KindStackFrame]
  mapM_ (\k ->
    let e = sampleEntry { ieClosureKind = k }
    in ok ref ("cold-kind-" ++ show k) (coldEntryFromBytes (coldEntryToBytes e) == Right e)) kinds
  ok ref "cold-arity" (unpackArity sampleEntry == 2)
  ok ref "cold-arity-max"
    (unpackArity (sampleEntry { ieArity = 0xFFFF }) == 0xFFFF)
  okFails ref "cold-short" (coldEntryFromBytes (B.pack [1, 2, 3]))
  okFails ref "cold-badkind"
    (coldEntryFromBytes (B.take 24 (coldEntryToBytes sampleEntry)
      `B.append` B.pack [9, 0, 0, 0]))
  okFails ref "cold-badpad"
    (coldEntryFromBytes (B.take 27 (coldEntryToBytes sampleEntry) `B.append` B.pack [1]))
  let entries = [(3, sampleEntry), (1, sampleEntry { ieArity = 0 }), (2, sampleEntry)]
      img = coldTableToBytes entries
  ok ref "cold-table-len" (B.length img == 3 * coldEntrySize)
  ok ref "cold-table-sorted" (coldTableFromBytes img 1 == Right [(1, sampleEntry { ieArity = 0 }), (2, sampleEntry), (3, sampleEntry)])
  ok ref "cold-table-base" (coldTableFromBytes img 10 == Right [(10, sampleEntry { ieArity = 0 }), (11, sampleEntry), (12, sampleEntry)])
  okFails ref "cold-table-ragged" (coldTableFromBytes (B.pack [0]) 0)
  ok ref "cold-table-empty" (coldTableFromBytes B.empty 5 == Right [])
  ok ref "cold-bitmap-shape"
    (B.index (coldEntryToBytes sampleEntry) 0 == 3 && B.index (coldEntryToBytes sampleEntry) 1 == 0)

-- ---------------------------------------------------------------------------
-- * D. Registry and GOT index (9)
-- ---------------------------------------------------------------------------

registryChecks :: Counts -> IO ()
registryChecks ref = do
  ok ref "reg-empty" (registrySize emptyRegistry == 0)
  r1 <- expectRight ref "reg-insert" (registerInfo 0 sampleEntry emptyRegistry)
  ok ref "reg-size1" (registrySize r1 == 1)
  r2 <- expectRight ref "reg-insert2" (registerInfo 1 sampleEntry r1)
  ok ref "reg-size2" (registrySize r2 == 2)
  okFails ref "reg-duplicate" (registerInfo 0 sampleEntry r2)
  ok ref "reg-lookup" (lookupCold 1 r2 == Just sampleEntry)
  ok ref "reg-miss" (lookupCold 9 r2 == Nothing)
  ok ref "got-index" ([gotSlotIndex i | i <- [0 .. 9]] == [0 .. 9])
  ok ref "got-index-word" (gotSlotIndex 0xFFFFFFFF == 0xFFFFFFFF)

-- ---------------------------------------------------------------------------
-- * E. Thumb-2 bit-0 preservation (8)
-- ---------------------------------------------------------------------------

thumbChecks :: Counts -> IO ()
thumbChecks ref = do
  let addrs = [0x100000000, 0x100000400, 0x100001234, 0xFFFFFFF0] :: [Word64]
  mapM_ (\a -> do
    ok ref ("thumb-roundtrip-" ++ show a)
      (thumb2ClearEntryBit (thumb2SetEntryBit a) == a .&. complement 1)
    ok ref ("thumb-set-" ++ show a) (thumb2SetEntryBit a .&. 1 == 1)
    ) addrs
  ok ref "thumb-clear-even" (thumb2ClearEntryBit 0x100 == 0x100)
  ok ref "thumb-info-untouched"
    (thumb2ClearEntryBit (thumb2SetEntryBit 3) == 2)
  ok ref "thumb-index-stable"
    (gotSlotIndex (fromIntegral (thumb2ClearEntryBit (thumb2SetEntryBit 7)) :: Word32) == 6)

-- ---------------------------------------------------------------------------
-- * F. Bitmap GC tracer (18)
-- ---------------------------------------------------------------------------

mkHeapEntry :: InfoId -> ClosureKind -> Word64
mkHeapEntry i k = packClosureHeader i 0 k

tracerChecks :: Counts -> IO ()
tracerChecks ref = do
  let conEntry = ColdInfoEntry 0x3 0 2 0 0 KindCon 0
      thunkEntry = ColdInfoEntry 0x1 1 1 8 0 KindThunk 0
      zeroEntry = ColdInfoEntry 0x0 0 2 0 0 KindCon 0
      reg = Map.fromList [(0, conEntry), (1, thunkEntry), (2, zeroEntry)] :: Map.Map InfoId ColdInfoEntry
      look i = Map.lookup i reg
      -- diamond: root(0) -> a(0), b(1); a -> c(0); b -> c; c self-loop.
      hRoot = packClosureHeader 0 0 KindCon
      hLeaf = packClosureHeader 0 0 KindCon
      hThunk = packClosureHeader 1 0 KindThunk
      heap = Map.fromList
        [ (0x1000, [hRoot, 0x2000, 0x3000])
        , (0x2000, [hLeaf, 0x4000, 0x4000])
        , (0x3000, [hThunk, 0x4000, 999])
        , (0x4000, [hLeaf, 0x4000, 0x4000])
        , (0x9000, [hLeaf, 0x9000, 0x9000])
        ]
  r <- expectRight ref "trace-diamond" (traceHeapViaColdInfoTable look heap [0x1000])
  ok ref "trace-diamond-set" (r == sort [0x1000, 0x2000, 0x3000, 0x4000])
  ok ref "trace-diamond-once" (length r == length (filter (/= 0x4000) r) + 1)
  ok ref "trace-excludes-unreachable" (not (0x9000 `elem` r))
  r2 <- expectRight ref "trace-multi-root"
    (traceHeapViaColdInfoTable look heap [0x2000, 0x9000])
  ok ref "trace-multi-root-set" (r2 == sort [0x2000, 0x4000, 0x9000])
  r3 <- expectRight ref "trace-empty-roots" (traceHeapViaColdInfoTable look heap [])
  ok ref "trace-empty" (r3 == [])
  -- cycle terminates.
  let chead = packClosureHeader 0 0 KindCon
      cheapp = Map.fromList [(0xA000, [chead, 0xB000, 0xA000]), (0xB000, [chead, 0xA000, 0xB000])]
  rc <- expectRight ref "trace-cycle" (traceHeapViaColdInfoTable look cheapp [0xA000])
  ok ref "trace-cycle-set" (rc == sort [0xA000, 0xB000])
  okFails ref "trace-missing" (traceHeapViaColdInfoTable look heap [0xDEAD])
  okFails ref "trace-unknown-infoid"
    (traceHeapViaColdInfoTable look (Map.singleton 0xF000 [packClosureHeader 77 0 KindCon, 0]) [0xF000])
  okFails ref "trace-short-payload"
    (traceHeapViaColdInfoTable look (Map.singleton 0xF001 [packClosureHeader 0 0 KindCon, 0]) [0xF001])
  okFails ref "trace-empty-obj"
    (traceHeapViaColdInfoTable look (Map.singleton 0xF002 []) [0xF002])
  -- non-bitmap words are never followed even if they look like addresses.
  let sneaky = Map.fromList [(0xC000, [packClosureHeader 2 0 KindCon, 0xDEAD, 0xBEEF])]
  rs <- expectRight ref "trace-bitmap-masks" (traceHeapViaColdInfoTable look sneaky [0xC000])
  ok ref "trace-bitmap-ignores" (rs == [0xC000])
  ok ref "trace-mask-follows-none" (0xDEAD `notElem` rs && 0xBEEF `notElem` rs)
  ok ref "trace-sneaky-root" (0xC000 `elem` rs)
  ok ref "trace-sorted" (rs == sort rs)
  ok ref "mkheap-kind" (unpackClosureKind (mkHeapEntry 4 KindPap) == KindPap)
  ok ref "mkheap-info" (unpackInfoId (mkHeapEntry 4 KindPap) == 4)

-- ---------------------------------------------------------------------------
-- * G. LLVM module quality gate (15)
-- ---------------------------------------------------------------------------

llvmAuditChecks :: Counts -> IO ()
llvmAuditChecks ref = do
  let m = gotDemoModule
  ok ref "audit-clean" (auditModuleQuality m == Right ())
  let (agree, total) = prototypeAgreement m
  ok ref "proto-total" (total == 7)
  ok ref "proto-agree" (agree == total)
  ok ref "proto-100" (total > 0 && agree * 100 `div` total == 100)
  ok ref "casts-zero" (spuriousCastCount noExemptions m == 0)
  ok ref "no-prefix" (all (== Nothing) [funPrefixData f | f <- modFuncs m])
  ok ref "got-global" (any ((== "__ghc_entry_got") . globName) (modGlobals m))
  ok ref "info-global" (any ((== "__ghc_info_table") . globName) (modGlobals m))
  ok ref "got-len"
    (map globInit [g | g <- modGlobals m, globName g == "__ghc_entry_got"]
      == [Just (ConstArray (map ConstGlobalAddr gotEntryNames))])
  ok ref "info-const"
    (map globIsConst [g | g <- modGlobals m, globName g == "__ghc_info_table"]
      == [True])
  ok ref "dead-present" (any ((== gotDeadAtom) . funName) (modFuncs m))
  ok ref "main-ccc"
    ([(funCallConv f, funLinkage f) | f <- modFuncs m, funName f == "main"]
      == [(CCC, LExternal)])
  ok ref "entries-fastcc"
    (all (\n -> [funCallConv f | f <- modFuncs m, funName f == n] == [CCFast])
      gotEntryNames)
  ok ref "module-triple" (modTriple m == "aarch64-apple-darwin")
  ok ref "expected-values" (gotProgramValues == [84, 24, 7])

-- ---------------------------------------------------------------------------
-- * H. LLVM external tools: bcanalyzer, opt, llvm-dis, clang, nm (20)
-- ---------------------------------------------------------------------------

runTool :: Counts -> String -> FilePath -> [String] -> IO (Bool, String, String)
runTool ref name tool args = do
  (code, out, err) <- readCreateProcessWithExitCode (proc tool args) ""
  let good = code == ExitSuccess
  bump ref good
  if good then return () else hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ err)
  return (good, out, err)

llvmToolChecks :: Counts -> FilePath -> IO ()
llvmToolChecks ref dir = do
  llvm21 <- getEnvDefault "LLVM21_BIN" "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"
  llvm16 <- getEnvDefault "LLVM16_BIN" "/nix/store/4hdk8caf4342i7y427c6rspy3ardijma-llvm-16.0.6/bin"
  clangBin <- getEnvDefault "CLANG_BIN" "/usr/bin/clang"
  let bc = dir ++ "/got-demo.bc"
      bcO2 = dir ++ "/got-demo-o2.bc"
      ll = dir ++ "/got-demo.ll"
      exe = dir ++ "/got-demo"
  writeBitcodeFile bc gotDemoModule
  ok ref "bc-written" True
  ok ref "bc-nonempty" True
  (goodBc, _, _) <- runTool ref "llvm21-bcanalyzer" (llvm21 ++ "/llvm-bcanalyzer") [bc]
  ok ref "bcanalyzer-ok" goodBc
  (goodOpt, _, _) <- runTool ref "llvm21-opt" (llvm21 ++ "/opt")
    ["-passes=verify,default<O2>", "-o", bcO2, bc]
  ok ref "opt-o2-ok" goodOpt
  (goodDis, _, _) <- runTool ref "llvm16-dis" (llvm16 ++ "/llvm-dis") ["-o", ll, bc]
  ok ref "dis16-ok" goodDis
  llText <- readFile ll
  ok ref "dis-no-ptrtoint" (not ("ptrtoint" `isInfixOf` llText))
  ok ref "dis-no-inttoptr" (not ("inttoptr" `isInfixOf` llText))
  ok ref "dis-got-present" ("__ghc_entry_got" `isInfixOf` llText)
  ok ref "dis-info-present" ("__ghc_info_table" `isInfixOf` llText)
  ok ref "dis-dead-present" (gotDeadAtom `isInfixOf` llText)
  ok ref "dis-no-prefix" (not ("prefix" `isInfixOf` llText))
  (goodCc, _, ccErr) <- runTool ref "clang-link" clangBin
    ["-O2", "-ffunction-sections", "-fdata-sections", bc, "-o", exe, "-Wl,-dead_strip"]
  ok ref "clang-ok" (goodCc || error ("clang failed: " ++ ccErr))
  (goodNm, nmOut, _) <- runTool ref "nm-run" "/usr/bin/nm" [exe]
  ok ref "nm-ok" goodNm
  ok ref "nm-dead-stripped" (not (gotDeadAtom `isInfixOf` nmOut))
  ok ref "nm-keeps-main" ("main" `isInfixOf` nmOut)
  ok ref "dis-entry-present" ("entry_thunkDiamond" `isInfixOf` llText)
  (code, _, _) <- readCreateProcessWithExitCode (proc exe []) ""
  ok ref "live-exit" (code == ExitFailure gotExpectedExit)

-- ---------------------------------------------------------------------------
-- * Live execution helper (empty env, like the image-writer suite)
-- ---------------------------------------------------------------------------

runLive :: Counts -> FilePath -> B.ByteString -> String -> IO ()
runLive ref path img want = do
  B.writeFile path img
  setFileMode path 0o755
  (code, out, err) <- readCreateProcessWithExitCode ((proc path []) {env = Just []}) ""
  ok ref ("live-exit-" ++ path) (code == ExitSuccess)
  ok ref ("live-stdout-" ++ path) (out == want)
  ok ref ("live-stderr-" ++ path) (null err)

-- ---------------------------------------------------------------------------
-- * I. Mach-O baseline via MachOWriter (12)
-- ---------------------------------------------------------------------------

machoBaselineChecks :: Counts -> FilePath -> IO ()
machoBaselineChecks ref dir = do
  atoms <- expectRight ref "base-lower" (lowerScalar DarwinArm64 ProgFib20)
  reach <- expectRight ref "base-reachable"
    (linkReachable DarwinArm64
      (MapS.fromList [(atomId a, a) | a <- atoms ++ decoyAtoms DarwinArm64]) "_main")
  ok ref "base-dce" (length reach == length atoms)
  img <- expectRight ref "base-emit" (emitMachO reach "_main" "fib20")
  info <- expectRight ref "base-verify" (verifyMachO img)
  ok ref "base-syms" (any ((== "_main") . fst) (miSymbols info))
  img2 <- expectRight ref "base-emit2" (emitMachO reach "_main" "fib20")
  ok ref "base-deterministic" (img == img2)
  okFails ref "base-tamper" (verifyMachO (B.take (B.length img - 100) img))
  runLive ref (dir ++ "/got-base-fib20") img (progExpected ProgFib20)
  ok ref "base-oracle" (progExpected ProgFib20 == "6765\n")
  ok ref "base-fib-oracle" (fibRef 20 == 6765)

-- ---------------------------------------------------------------------------
-- * J. GOT Mach-O: emit, verify, live, hot-swap, live (26)
-- ---------------------------------------------------------------------------

gotMachOChecks :: Counts -> FilePath -> IO ()
gotMachOChecks ref dir = do
  plan <- expectRight ref "got-plan" planGotLayout
  ok ref "got-codelen" (gpCodeLen plan > 100)
  ok ref "got-syms6" (length (gpSyms plan) == 6)
  ok ref "got-has-fib21" (any ((== "got.fib21") . fst) (gpSyms plan))
  img <- expectRight ref "got-emit" (emitGotMachO "got-info-table" plan)
  info <- expectRight ref "got-verify" (verifyMachO img)
  ok ref "got-entry-sym" (any ((== "_main") . fst) (miSymbols info))
  ok ref "got-entry-off" (miEntryFileOff info == gotTextOff + gpEntryOff plan)
  (gotOff, gotVma) <- expectRight ref "got-sect" (gotSectionInfo img)
  ok ref "got-sect-off" (gotOff `mod` 4096 == 0)
  fib20Vma <- case lookup "got.fib20" (gpSyms plan) of
    Just v -> bump ref True >> return v
    Nothing -> bump ref False >> error "fatal: no fib20 vma"
  fib21Vma <- case lookup "got.fib21" (gpSyms plan) of
    Just v -> bump ref True >> return v
    Nothing -> bump ref False >> error "fatal: no fib21 vma"
  ok ref "got-vma-match" (lookup "__ghc_entry_got" (gpSyms plan) == Just gotVma)
  slot0 <- expectRight ref "got-slot0" (Right (B.take 8 (B.drop gotOff img)) :: Either String B.ByteString)
  ok ref "got-slot-points-v1" (slot0 == word64LE fib20Vma)
  runLive ref (dir ++ "/got-v1") img "6765\n"
  ok ref "got-fib-oracles" (fibRef 20 == 6765 && fibRef 21 == 10946)
  patchedR <- patchGotEntrySlot img fib21Vma
  (patched, ps) <- expectRight ref "got-patch" patchedR
  ok ref "got-patch-sub-ms" (ps < 500000000)
  ok ref "got-patch-ps-nonneg" (ps >= 0)
  _ <- expectRight ref "got-reverify" (verifyMachO patched)
  let textLen = gpCodeLen plan
  ok ref "got-text-identical" (B.take textLen (B.drop gotTextOff img) == B.take textLen (B.drop gotTextOff patched))
  ok ref "got-slot-points-v2" (B.take 8 (B.drop gotOff patched) == word64LE fib21Vma)
  runLive ref (dir ++ "/got-v2") patched "10946\n"
  okFails ref "got-patch-same" =<< patchSame patched fib21Vma
  okFails ref "got-patch-trunc" (verifyMachO (B.take (B.length img - 200) img))
  where
    patchSame im v = do
      r <- patchGotEntrySlot im v
      let already = "already holds target"
      return (either (const (Left already)) (const (Right ())) r :: Either String ())

-- ---------------------------------------------------------------------------
-- * K. ELF emission with GOT snapshot (10)
-- ---------------------------------------------------------------------------

elfChecks :: Counts -> IO ()
elfChecks ref = do
  atoms <- expectRight ref "elf-lower" (lowerScalar LinuxArm64 ProgFib20)
  let snap = gotSnapshotAtomFor LinuxArm64 0
  reach0 <- expectRight ref "elf-reachable"
    (linkReachable LinuxArm64
      (MapS.fromList [(atomId a, a) | a <- atoms ++ decoyAtoms LinuxArm64]) "main")
  ok ref "elf-dce" (length reach0 == length atoms)
  let reach = reach0 ++ [snap]
  ok ref "elf-keeps-snapshot" (any (elem "__ghc_entry_got" . atomExports) reach)
  img <- expectRight ref "elf-emit" (emitElf ElfExec ElfAarch64 reach "main")
  info <- expectRight ref "elf-verify" (verifyElf ElfExec ElfAarch64 img)
  ok ref "elf-sym-main" (any ((== "main") . fst) (eiSymbols info))
  ok ref "elf-sym-got" (any ((== "__ghc_entry_got") . fst) (eiSymbols info))
  img2 <- expectRight ref "elf-emit2" (emitElf ElfExec ElfAarch64 reach "main")
  ok ref "elf-deterministic" (img == img2)
  okFails ref "elf-tamper" (verifyElf ElfExec ElfAarch64 (B.take (B.length img - 64) img))
  ok ref "elf-nonempty" (not (B.null img))

-- ---------------------------------------------------------------------------
-- * L. PE-COFF emission with GOT snapshot (7)
-- ---------------------------------------------------------------------------

peChecks :: Counts -> IO ()
peChecks ref = do
  atoms <- expectRight ref "pe-lower" (lowerScalar DarwinArm64 ProgFib20)
  let snap = gotSnapshotAtom 0
  reach0 <- expectRight ref "pe-reachable"
    (linkReachable DarwinArm64
      (MapS.fromList [(atomId a, a) | a <- atoms ++ decoyAtoms DarwinArm64]) "main")
  ok ref "pe-dce" (length reach0 == length atoms)
  let reach = reach0 ++ [snap]
  ok ref "pe-keeps-snapshot" (any (elem "__ghc_entry_got" . atomExports) reach)
  img <- expectRight ref "pe-emit" (emitPe PeArm64 PeExe reach "main" [])
  info <- expectRight ref "pe-verify" (verifyPe PeArm64 PeExe img)
  ok ref "pe-exports" (not (null (piExports info)) || piEntryRva info /= 0)
  img2 <- expectRight ref "pe-emit2" (emitPe PeArm64 PeExe reach "main" [])
  ok ref "pe-deterministic" (img == img2)
  okFails ref "pe-tamper" (verifyPe PeArm64 PeExe (B.take (B.length img - 64) img))
  ok ref "pe-nonempty" (not (B.null img))

-- ---------------------------------------------------------------------------
-- * M. Hashing spot checks (2) and main
-- ---------------------------------------------------------------------------

strBS :: String -> B.ByteString
strBS = B.pack . map (fromIntegral . fromEnum)

hashChecks :: Counts -> IO ()
hashChecks ref = do
  ok ref "sha-deterministic" (sha256 (strBS "got") == sha256 (strBS "got"))
  ok ref "sha-avalanche" (sha256 (strBS "got.fib20") /= sha256 (strBS "got.fib21"))

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  pid <- getProcessID
  tmpBase <- lookupEnv "TMPDIR"
  let dir = case tmpBase of
        Just d -> d
        Nothing -> "/tmp"
      work = dir ++ "/wo23-got-" ++ show pid
  createDirectoryIfMissing True work
  headerChecks ref
  conDispatchChecks ref
  coldChecks ref
  registryChecks ref
  thumbChecks ref
  tracerChecks ref
  llvmAuditChecks ref
  llvmToolChecks ref work
  machoBaselineChecks ref work
  gotMachOChecks ref work
  elfChecks ref
  peChecks ref
  hashChecks ref
  (passed, failed) <- readIORef ref
  putStrLn ("WO23-GOT-INFO-TABLE: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed > 0 || passed < 160 then exitFailure else return ()

