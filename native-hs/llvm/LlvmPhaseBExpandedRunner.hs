-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Live Post-@TNTC@ zero-cast @LLVM Phase B@ campaign runner (@WO60@).
--
-- For every benchmark cell and NoFib program this runner executes the
-- full pipeline in two lock-aware phases:
--
-- * @build@: oracle @ghc -O2@ build, pure-Haskell @.bc@ emission
--   ('writeBitcodeFile'), 'BitcodeLinter' on raw and 'BitcodeOpt'-piped
--   modules, @llvm-dis@ cast audit on both, @opt
--   -passes=verify,default\<O2\>@ on both, @clang -O2@ native Mach-O
--   link (with the minimal C RTS @.dylib@ for FFI cells), and exact
--   stdout parity.
-- * @timing@: paired @warm@ (in-process per-iteration kernel
--   nanoseconds from @--timed@ runs: oracle lines, @---TIMING---@,
--   accumulation, then one @CLOCK_MONOTONIC@ (@clock_gettime@ on LLVM,
--   @GHC.Clock.getMonotonicTimeNSec@ natively) line per timed
--   iteration after untimed warmups; never fork+exec) and @cold@
--   (fresh-process whole-process walls), @blocks >= 5@ per mode.
--
-- Remote build (GHC 9.14; execute on the remote host, never locally):
--
-- @
-- GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- $GHC -O1 -Wall -Werror -inative-hs/llvm \
--   -inative-hs/llvm \
--   native-hs/llvm/LlvmPhaseBExpandedMain.hs \
--   native-hs/llvm/cbits/wo60_clock.c \
--   -outputdir /tmp/wo60-build -o /tmp/wo60-runner
-- @
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
module LlvmPhaseBExpandedRunner
  ( Config (..)
  , defaultConfig
  , wo60WorkDir
  , itemDir
  , benchSummaryWorkPath
  , nofibSummaryWorkPath
  , evidencePath
  , WorkItem (..)
  , allWorkItems
  , needsFfiLib
  , coldOnlySet
  , isColdOnly
  , joinWith
  , jstrS
  , appendB3
  , countCasts
  , BuildEvidence (..)
  , evidenceLine
  , workItemIndexB3
  , lookupWorkB3
  , workItemCountB3
  , runBuildPhase
  , runTimingPhase
  ) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (writeBitcodeFile)
import BitcodeLinter (lintModule)
import BitcodeOpt (runBitcodePipeline)
import LlvmIrQualityAudit (prototypeAgreement)
import LlvmPhaseBExpandedCorpus (BenchCell (..), benchCells)
import LlvmPhaseBExpandedCorpus2 (benchCells2)
import LlvmPhaseBExpandedCorpus3 (benchCells3)
import LlvmPhaseBNofibSuite (NofibProg (..), nofibProgs)

import Control.Concurrent (threadDelay)
import Control.Monad (unless, when)
import Data.Char (isAlphaNum)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)
import Foreign.C.Types (CULong (..))
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , removeDirectoryRecursive
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- * Uptime clock (CLOCK_UPTIME_RAW, nanoseconds)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "wo60_uptime_ns"
  wo60UptimeNS :: IO CULong

-- | Current @CLOCK_UPTIME_RAW@ time in nanoseconds.
uptimeNS :: IO Word64
uptimeNS = fmap fromIntegral wo60UptimeNS

-- ---------------------------------------------------------------------------
-- * Configuration
-- ---------------------------------------------------------------------------

-- | Campaign configuration (tool paths overridable via environment).
data Config = Config
  { cfgLlvmBin :: !FilePath
  , cfgClang :: !FilePath
  , cfgGhc :: !FilePath
  , cfgHost :: !String
  , cfgBlocks :: !Int
  , cfgWorkDir :: !FilePath
  }

-- | Default scratch root on the measurement host.
wo60WorkDir :: FilePath
wo60WorkDir = "/tmp/wo60-llvm-expanded"

-- | Resolve configuration from the environment.
defaultConfig :: Int -> FilePath -> IO Config
defaultConfig blocks work = do
  llvmBin <- envDefault "LLVM_BIN"
    "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
  clangEnv <- lookupEnv "CLANG_BIN"
  clangGuess <- case clangEnv of
    Just path -> return path
    Nothing -> do
      let primary = "/nix/store/g8ygy4cj8gizpf47cpycr64fpkimchc8-clang-wrapper-21.1.8/bin/clang"
      exists <- doesFileExist primary
      return (if exists then primary else "/usr/bin/clang")
  ghcPath <- envDefault "NATIVE_GHC"
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
  host <- envDefault "HOST" "aarch64-darwin-3.lan"
  return Config
    { cfgLlvmBin = llvmBin
    , cfgClang = clangGuess
    , cfgGhc = ghcPath
    , cfgHost = host
    , cfgBlocks = blocks
    , cfgWorkDir = work
    }

envDefault :: String -> String -> IO String
envDefault var def = do
  found <- lookupEnv var
  case found of
    Just path -> return path
    Nothing -> return def

-- ---------------------------------------------------------------------------
-- * Work items and paths
-- ---------------------------------------------------------------------------

-- | One measurable unit: a benchmark cell or a NoFib program.
data WorkItem = WorkItem
  { wiKind :: !String
  , wiKey :: !String
  , wiVariant :: !String
  , wiCategory :: !String
  , wiOracle :: !String
  , wiModule :: !LlvmModule
  } deriving (Show)

-- | True for the FFI downcall cells (need the test @.dylib@ at link).
needsFfiLib :: WorkItem -> Bool
needsFfiLib wi = wiKind wi == "bench" && wiKey wi == "ffi-downcall-upcall"

-- Note [B3 LLVM Corpus Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Host-side corpus/harness builders stay O(N log N) with
-- byte-identical reports (per-module @See Note@ pointers mark every
-- rewritten site):
--
-- * membership tests use strict 'Set's ('coldOnlySet'), never list
--   'elem' scans;
-- * JSON/report fragments join in one pass through 'ShowS'
--   difference lists ('jstrS', 'joinWith'), never quadratic
--   left-nested '(++)' or recursive @(c ++ sep ++ rest)@ splices;
-- * per-item kernel samples accumulate newest-first with function
--   composition ('runTimedWarm'), materialized once;
-- * per-function fact indexing builds one ascending 'Map' over the
--   flat stream ('LlvmTier4Clean.flatAt') instead of an 'indexList'
--   scan per position, predecessor edges combine as composed
--   @(s :)@ difference lists, and the same-block CSE table is a
--   strict 'Map' keyed by the instruction spelling (derived 'Show'
--   is injective, so the key coincides with '(==)');
-- * harness string scrubbing uses explicit predicates and 'ShowS'
--   escapes ('MstgLlvmNofibHarness.jsonStrS',
--   'MstgLlvmNofibHarness.isSpaceByte'), and oracle-embedding
--   escapes likewise ('LlvmPhaseBExpandedCorpus3.hsEscapeS').
-- No flags, no benchmark special-casing; every rewrite preserves
-- exact stdout/JSON bytes.
--
-- Rem-b3 remainder (this slice): the sites the first pass left
-- behind now move to the same discipline, still byte-identical:
--
-- * 'countCasts' (here and its twins in 'MstgLlvmBenchSuite' and
--   'MstgLlvmNofibHarness') counted three 'filter' passes over the
--   disassembly lines; it now folds all three counters in one
--   strict pass. The triple is unchanged element-for-element.
-- * 'evidenceLine' spliced eighteen @(++)@ fragments left-nested;
--   it now composes one 'ShowS' pipeline ('jstrS' pieces applied in
--   the same order) and materializes once.
-- * 'allWorkItems' consed two left-nested @(++)@ joins over the
--   corpus cell lists; 'appendB3' splices the chunks with one
--   difference-list composition, copying every cell once.
-- * 'workItemIndexB3' builds one strict 'Map' over 'allWorkItems'
--   in a single 'foldl''; 'lookupWorkB3' probes it in O(log N).
--   The index intentionally does NOT replace the campaign
--   traversal: duplicate @(kind, key, variant)@ triples would
--   collapse in a 'Map' while the list keeps both, so both shapes
--   coexist and the check pins their agreement on the
--   duplicate-free campaign lists.
-- * 'MstgLlvmBenchSuite.castCounts', its 'walkFiles', its
--   'timeBinary' mean, and its 'castsJson'\/'kernelCell'\/
--   'benchReport' chains; 'MstgLlvmNofibHarness.countCasts',
--   its 'walkFiles', its 'definesGlobal' prefix, its
--   'renderResult'\/'renderReport' chains, its 'genArgs' splices,
--   and its 'mean'\/geomean folds receive the same treatment at
--   their own 'See Note' sites.
-- * strict census/index trios ('benchCellCountB3',
--   'benchCellNameSetB3', 'memberBenchB3' per corpus slice;
--   'nofibProgIndexB3'\/'lookupNofibB3' over the NoFib suite) give
--   campaign tooling O(1)\/O(log N) probes built in one strict
--   pass, pinned against the plain list folds by the check.

-- | Cold-only cells: measured cold-e2e only, never warm-jit. These are
-- the Tier 4 compile cells plus the @cancel-O0@ watchdog subvariant.
-- A strict 'Set' keeps the per-item test O(log N).
-- See Note [B3 LLVM Corpus Perf].
coldOnlySet :: Set (String, String)
coldOnlySet = Set.fromList
  [ ("compile-module-graph", "default")
  , ("self-compile-hello", "backend")
  , ("self-compile-hello", "source_composite")
  , ("exception-catch-unwind", "cancel-O0")
  ]

-- | True for cold-only benchmark cells.
isColdOnly :: WorkItem -> Bool
isColdOnly wi = wiKind wi == "bench"
  && Set.member (wiKey wi, wiVariant wi) coldOnlySet

-- | Single-pass splice of chunk lists: the difference-list
-- composition is applied once, so every chunk is copied exactly
-- once instead of once per preceding @(++)@.
-- See Note [B3 LLVM Corpus Perf].
appendB3 :: [[a]] -> [a]
appendB3 chunks = go id chunks
  where
    -- Total strict splice (explicit recursion replacing
    -- 'Data.List.foldl''): the difference-list composition is still
    -- applied once, so every chunk is copied exactly once.
    go :: ([a] -> [a]) -> [[a]] -> [a]
    go acc [] = acc []
    go acc (xs : xss) =
      let !accNext = acc . (xs ++)
      in accNext `seq` go accNext xss


-- | All 39 benchmark cells plus all 12 NoFib programs.
allWorkItems :: [WorkItem]
allWorkItems = appendB3
  [ [ WorkItem "bench" (bcBench c) (bcVariant c) "bench" (bcOracle c) (bcModule c)
    | c <- appendB3 [benchCells, benchCells2, benchCells3]
    ]
  , [ WorkItem "nofib" (npName p) "default" (npCategory p)
           (npOracle p) (npModule p)
    | p <- nofibProgs
    ]
  ]

-- | Campaign work-item census in one strict pass (no repeated
-- 'length' traversals by tooling).
-- See Note [B3 LLVM Corpus Perf].
workItemCountB3 :: Int
workItemCountB3 = go 0 allWorkItems
  where
    -- Total strict census (explicit recursion replacing
    -- 'Data.List.foldl'').
    go :: Int -> [WorkItem] -> Int
    go !n [] = n
    go !n (_ : rest) = go (n + 1) rest

-- | Strict single-pass index from @(kind, key, variant)@ to the
-- work item: O(log N) probes for campaign tooling instead of
-- repeated linear scans. It does NOT replace the 'allWorkItems'
-- traversal (duplicate triples collapse in a 'Map'); the check
-- pins their agreement on the duplicate-free campaign lists.
-- See Note [B3 LLVM Corpus Perf].
workItemIndexB3 :: Map.Map (String, String, String) WorkItem
workItemIndexB3 = go Map.empty allWorkItems
  where
    -- Total strict index build (explicit recursion replacing
    -- 'Data.List.foldl'').
    go :: Map.Map (String, String, String) WorkItem -> [WorkItem]
       -> Map.Map (String, String, String) WorkItem
    go acc [] = acc
    go acc (wi : rest) =
      let !accNext =
            Map.insert (wiKind wi, wiKey wi, wiVariant wi) wi acc
      in go accNext rest

-- | O(log N) work-item probe. 'Nothing' on unknown triples.
-- See Note [B3 LLVM Corpus Perf].
lookupWorkB3 :: String -> String -> String -> Maybe WorkItem
lookupWorkB3 kind key variant =
  Map.lookup (kind, key, variant) workItemIndexB3

-- | Scratch directory for one item (@:@-free).
itemDir :: FilePath -> WorkItem -> FilePath
itemDir work wi = work </> (wiKind wi ++ "--" ++ sanitize (wiKey wi)
  ++ (if wiKind wi == "bench" then "--" ++ sanitize (wiVariant wi) else ""))
  where
    sanitize = map (\ch -> if isAlphaNum ch || ch == '-' then ch else '-')

-- | Workdir paths for the two dashboard JSON reports.
benchSummaryWorkPath :: FilePath -> FilePath
benchSummaryWorkPath work = work </> "llvm-phaseb-expanded-bench.json"

-- | Workdir path for the NoFib dashboard JSON report.
nofibSummaryWorkPath :: FilePath -> FilePath
nofibSummaryWorkPath work = work </> "llvm-phaseb-nofib-summary.json"

-- | Workdir path for the per-item build evidence log.
evidencePath :: FilePath -> FilePath
evidencePath work = work </> "evidence.jsonl"

-- ---------------------------------------------------------------------------
-- * Small harness helpers
-- ---------------------------------------------------------------------------

report :: String -> Bool -> IO Bool
report label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

requireFile :: String -> FilePath -> IO Bool
requireFile label path = do
  exists <- doesFileExist path
  unless exists $
    hPutStrLn stderr ("missing executable for " ++ label ++ ": " ++ path)
  report ("tool present: " ++ label) exists

isOk :: ExitCode -> Bool
isOk code = case code of
  ExitSuccess -> True
  ExitFailure _ -> False

resetDir :: FilePath -> IO ()
resetDir dir = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir

-- | Count @ptrtoint@, @inttoptr@ and pointer @bitcast@ lines in a
-- single strict pass: one fold over the disassembly lines carries
-- all three counters, instead of three 'filter' traversals.
-- See Note [B3 LLVM Corpus Perf].
countCasts :: String -> (Int, Int, Int)
countCasts ll = go (0, 0, 0) (lines ll)
  where
    -- Total strict single-pass count (explicit recursion replacing
    -- 'Data.List.foldl'').
    go :: (Int, Int, Int) -> [String] -> (Int, Int, Int)
    go acc [] = acc
    go (!p, !i, !b) (l : rest) =
      let !accNext =
            ( p + fromEnum ("ptrtoint" `isInfixOf` l)
            , i + fromEnum ("inttoptr" `isInfixOf` l)
            , b + fromEnum ("bitcast" `isInfixOf` l && "ptr" `isInfixOf` l)
            )
      in go accNext rest

-- | Run a binary once with a 300 s cap, returning its stdout.
runOnce :: FilePath -> IO (Either String String)
runOnce app = do
  mres <- timeout (300 * 1000000) (readProcessWithExitCode app [] "")
  case mres of
    Nothing -> return (Left (app ++ ": timed out after 300s"))
    Just (ExitFailure c, _out, err) ->
      return (Left (app ++ ": exit " ++ show c ++ ": " ++ take 500 err))
    Just (ExitSuccess, stdoutStr, _err) -> return (Right stdoutStr)

-- ---------------------------------------------------------------------------
-- * Build phase (holds the remote @ghc@ lock)
-- ---------------------------------------------------------------------------

-- | Per-item build evidence, one line per item in @evidence.jsonl@.
data BuildEvidence = BuildEvidence
  { beKey :: !String
  , beLintRaw :: !Int
  , beLintPipe :: !Int
  , beProtoAgree :: !Int
  , beProtoTotal :: !Int
  , beRawCasts :: !(Int, Int, Int)
  , bePipeCasts :: !(Int, Int, Int)
  , beOptRaw :: !Int
  , beOptPipe :: !Int
  , beParity :: !Bool
  , beNativeBytes :: !Int
  , beLlvmBytes :: !Int
  }

-- | Per-item build evidence rendered as one 'ShowS' pipeline: the
-- same 'jstrS' pieces in the same order, materialized once instead
-- of eighteen left-nested @(++)@ splices. Byte-identical output.
-- See Note [B3 LLVM Corpus Perf].
evidenceLine :: WorkItem -> BuildEvidence -> String
evidenceLine wi be = pipeline ""
  where
    pipeline =
      showChar '{'
      . jstrS "kind" . showChar ':' . jstrS (wiKind wi) . showChar ','
      . jstrS "key" . showChar ':' . jstrS (wiKey wi) . showChar ','
      . jstrS "variant" . showChar ':' . jstrS (wiVariant wi) . showChar ','
      . jstrS "lint_raw" . showChar ':' . shows (beLintRaw be) . showChar ','
      . jstrS "lint_pipe" . showChar ':' . shows (beLintPipe be) . showChar ','
      . jstrS "proto_agree" . showChar ':' . shows (beProtoAgree be) . showChar ','
      . jstrS "proto_total" . showChar ':' . shows (beProtoTotal be) . showChar ','
      . jstrS "raw_casts" . showChar ':' . tripleS (beRawCasts be) . showChar ','
      . jstrS "pipe_casts" . showChar ':' . tripleS (bePipeCasts be) . showChar ','
      . jstrS "opt_raw" . showChar ':' . shows (beOptRaw be) . showChar ','
      . jstrS "opt_pipe" . showChar ':' . shows (beOptPipe be) . showChar ','
      . jstrS "parity" . showChar ':'
      . showString (if beParity be then "true" else "false") . showChar ','
      . jstrS "native_bytes" . showChar ':' . shows (beNativeBytes be) . showChar ','
      . jstrS "llvm_bytes" . showChar ':' . shows (beLlvmBytes be)
      . showChar '}'
    tripleS (a, b, c) =
      showChar '['
      . shows a . showChar ','
      . shows b . showChar ','
      . shows c
      . showChar ']'

-- | Join fragments with a separator in a single pass: a 'ShowS'
-- difference list, materialized once. See Note [B3 LLVM Corpus Perf].
joinWith :: String -> [String] -> String
joinWith sep xs = go xs ""
  where
    go [] = id
    go [c] = (c ++)
    go (c : cs) = (c ++) . (sep ++) . go cs

-- | JSON string escaping as a 'ShowS' builder: one pass, no
-- intermediate fragments. See Note [B3 LLVM Corpus Perf].
jstrS :: String -> ShowS
jstrS s = ('"' :) . escAll s . ('"' :)
  where
    escAll [] = id
    escAll (c : cs) = esc c . escAll cs
    esc '"' = ("\\\"" ++)
    esc '\\' = ("\\\\" ++)
    esc '\n' = ("\\n" ++)
    esc other = (other :)

jstr :: String -> String
jstr s = jstrS s ""

-- | True when an item's previous build outputs can be reused: the
-- oracle source and the pretty-printed module both match the current
-- inputs and both binaries exist. The expensive @ghc -O2@ rerun is
-- then skipped; emission, audits, the @clang@ link and the parity
-- runs still execute on every campaign.
checkBuildCache :: WorkItem -> FilePath -> FilePath -> FilePath -> FilePath -> IO Bool
checkBuildCache wi oracleHs moduleShow nativeApp app = do
  mOldOracle <- readOld oracleHs
  mOldModule <- readOld moduleShow
  haveNative <- doesFileExist nativeApp
  haveLlvm <- doesFileExist app
  return (mOldOracle == Just (wiOracle wi)
    && mOldModule == Just (show (wiModule wi))
    && haveNative && haveLlvm)
  where
    readOld :: FilePath -> IO (Maybe String)
    readOld path = do
      exists <- doesFileExist path
      if not exists
        then return Nothing
        else do
          txt <- readFile path
          length txt `seq` return (Just txt)

-- | Build one item end to end. Returns evidence on success. The
-- linked clock object supplies @wo60_opaque_i64@ (and the uptime clock)
-- to every LLVM binary; @opt -O2@ only ever sees the declaration, so
-- timed kernels keep an unmodelable input.
buildItem :: Config -> FilePath -> FilePath -> WorkItem
        -> IO (Either String BuildEvidence)
buildItem cfg dylib clockObj wi = do
  let dir = itemDir (cfgWorkDir cfg) wi
      label = wiKind wi ++ ":" ++ wiKey wi
        ++ (if wiKind wi == "bench" then ":" ++ wiVariant wi else "")
      oracleHs = dir </> "Oracle.hs"
      nativeObj = dir </> "native-obj"
      nativeApp = dir </> "native-app"
      moduleShow = dir </> "Module.show"
      rawBc = dir </> "raw.bc"
      pipeBc = dir </> "pipe.bc"
      rawLl = dir </> "raw.ll"
      pipeLl = dir </> "pipe.ll"
      app = dir </> "app"
      nativeOut = dir </> "native.out"
      llvmOut = dir </> "llvm.out"
  createDirectoryIfMissing True dir
  eGhc <- do
    cached <- checkBuildCache wi oracleHs moduleShow nativeApp app
    if cached
      then do
        putStrLn ("reused " ++ label ++ " native-app (cache hit)")
        return (Right ())
      else do
        resetDir dir
        createDirectoryIfMissing True nativeObj
        writeFile oracleHs (wiOracle wi)
        writeFile moduleShow (show (wiModule wi))
        -- Native oracle build: @-O2@ with full-laziness and CSE disabled
        -- so each printed value is recomputed (zero CAF memoization),
        -- matching the direct-plus-GOT double evaluation of the LLVM
        -- binaries.
        (ghcCode, _out, ghcErr) <- readProcessWithExitCode (cfgGhc cfg)
          ["-O2", "-fno-full-laziness", "-fno-cse", "-outputdir", nativeObj
          , oracleHs, "-o", nativeApp] ""
        if isOk ghcCode
          then return (Right ())
          else return
            (Left (label ++ ": native ghc -O2 failed: " ++ take 500 ghcErr))
  case eGhc of
    Left err -> return (Left err)
    Right () -> do
      -- Pure-Haskell .bc emission + lint on the raw module.
      writeBitcodeFile rawBc (wiModule wi)
      let lintRaw = lintModule (wiModule wi)
          (agree, total) = prototypeAgreement (wiModule wi)
      case runBitcodePipeline ["all"] (wiModule wi) of
        Left err -> return (Left (label ++ ": BitcodeOpt failed: " ++ err))
        Right (piped, _stats) -> do
          let lintPipe = lintModule piped
          writeBitcodeFile pipeBc piped
          -- Disassemble both for the cast audit.
          (disRawCode, rawText, disRawErr) <- readProcessWithExitCode
            (cfgLlvmBin cfg </> "llvm-dis") ["-o", rawLl, rawBc] ""
          (disPipeCode, pipeText, disPipeErr) <- readProcessWithExitCode
            (cfgLlvmBin cfg </> "llvm-dis") ["-o", pipeLl, pipeBc] ""
          if not (isOk disRawCode && isOk disPipeCode)
            then return (Left (label ++ ": llvm-dis failed: "
              ++ take 300 (disRawErr ++ disPipeErr)))
            else do
              let rawCasts = countCasts rawText
                  pipeCasts = countCasts pipeText
              -- opt verify on both modules.
              (optRawCode, _o1, optRawErr) <- readProcessWithExitCode
                (cfgLlvmBin cfg </> "opt")
                ["-passes=verify,default<O2>", "-disable-output", rawBc] ""
              (optPipeCode, _o2, optPipeErr) <- readProcessWithExitCode
                (cfgLlvmBin cfg </> "opt")
                ["-passes=verify,default<O2>", "-disable-output", pipeBc] ""
              if not (isOk optRawCode && isOk optPipeCode)
                then return (Left (label ++ ": opt verify failed: "
                  ++ take 300 (optRawErr ++ optPipeErr)))
                else do
                  -- Link the piped module plus the clock/barrier
                  -- object (every binary may call @wo60_opaque_i64@).
                  let linkArgs = ["-O2", pipeBc, clockObj, "-o", app]
                        ++ [dylib | needsFfiLib wi]
                  (clangCode, _o3, clangErr) <- readProcessWithExitCode
                    (cfgClang cfg) linkArgs ""
                  if not (isOk clangCode)
                    then return (Left (label ++ ": clang link failed: "
                      ++ take 500 clangErr))
                    else do
                      eNative <- runOnce nativeApp
                      eLlvm <- runOnce app
                      case (eNative, eLlvm) of
                        (Right nOut, Right lOut) -> do
                          writeFile nativeOut nOut
                          writeFile llvmOut lOut
                          let ok = nOut == lOut
                          _ <- report (label ++ ": byte-identical stdout") ok
                          _ <- report (label ++ ": lint raw clean")
                            (null lintRaw)
                          _ <- report (label ++ ": lint pipe clean")
                            (null lintPipe)
                          unless (null lintRaw) $
                            hPutStrLn stderr
                              (label ++ " raw lint: "
                                ++ take 1000 (show lintRaw))
                          unless (null lintPipe) $
                            hPutStrLn stderr
                              (label ++ " pipe lint: "
                                ++ take 1000 (show lintPipe))
                          let ev = BuildEvidence
                                { beKey = label
                                , beLintRaw = length lintRaw
                                , beLintPipe = length lintPipe
                                , beProtoAgree = agree
                                , beProtoTotal = total
                                , beRawCasts = rawCasts
                                , bePipeCasts = pipeCasts
                                , beOptRaw = codeInt optRawCode
                                , beOptPipe = codeInt optPipeCode
                                , beParity = ok
                                , beNativeBytes = length nOut
                                , beLlvmBytes = length lOut
                                }
                          return (Right ev)
                        (Left err, _) -> return (Left (label ++ ": " ++ err))
                        (_, Left err) -> return (Left (label ++ ": " ++ err))
  where
    codeInt ExitSuccess = 0
    codeInt (ExitFailure n) = n

-- | The linked C clock\/barrier source, kept in sync with
-- @native-hs\/llvm\/cbits\/wo60_clock.c@. Embedded (like
-- 'ffiHelperSrc') so the campaign is self-contained on the measurement
-- host: the runner writes this to the workdir and compiles it once per
-- campaign, then links the object into every LLVM binary (the timed
-- kernels call @wo60_opaque_i64@, which must resolve at link time even
-- though @opt -O2@ only ever sees its declaration).
clockSrc :: String
clockSrc = unlines
  [ "// SPDX-License-Identifier: Apache-2.0"
  , "// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd."
  , "// Monotonic raw clock for WO60 warm-loop timing:"
  , "// clock_gettime(CLOCK_UPTIME_RAW) in nanoseconds."
  , "#include <stdint.h>"
  , "#include <time.h>"
  , ""
  , "uint64_t wo60_uptime_ns(void) {"
  , "  struct timespec ts;"
  , "  clock_gettime(CLOCK_UPTIME_RAW, &ts);"
  , "  return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;"
  , "}"
  , ""
  , "/* Opaque identity barrier for benchmark kernels: returns @x@, but the"
  , " * compiler barrier (which clobbers the register holding @x@) keeps any"
  , " * compilation unit that only sees the declaration from reasoning about"
  , " * the result. Threading a kernel trip count or seed through this keeps"
  , " * @opt -O2@ (and @clang -O2@ at link time) from constant-folding or"
  , " * hoisting the kernel out of the timed bracket, while stdout is"
  , " * bit-identical since the runtime value is exactly @x@. */"
  , "int64_t wo60_opaque_i64(int64_t x) {"
  , "  __asm__ volatile(\"\" : \"+r\" (x));"
  , "  return x;"
  , "}"
  ]

-- | Compile the clock\/barrier source to an object once per campaign.
buildClockObj :: Config -> IO (Either String FilePath)
buildClockObj cfg = do
  let dir = cfgWorkDir cfg </> "cclock"
      src = dir </> "wo60_clock.c"
      obj = dir </> "wo60_clock.o"
  createDirectoryIfMissing True dir
  writeFile src clockSrc
  (code, _out, err) <- readProcessWithExitCode (cfgClang cfg)
    ["-O2", "-c", src, "-o", obj] ""
  if isOk code
    then return (Right obj)
    else return (Left ("clock object build failed: " ++ take 500 err))

-- | Build the test @.dylib@ once per campaign.
buildFfiLib :: Config -> IO (Either String FilePath)
buildFfiLib cfg = do
  let dir = cfgWorkDir cfg </> "cstub"
      src = dir </> "wo60_ffi_helper.c"
      dylib = dir </> "libwo60ffi.dylib"
  createDirectoryIfMissing True dir
  writeFile src ffiHelperSrc
  (code, _out, err) <- readProcessWithExitCode (cfgClang cfg)
    ["-dynamiclib", "-O2", src, "-o", dylib] ""
  if isOk code
    then return (Right dylib)
    else return (Left ("cstub dylib build failed: " ++ take 500 err))

ffiHelperSrc :: String
ffiHelperSrc = unlines
  [ "// SPDX-License-Identifier: Apache-2.0"
  , "// Minimal C RTS stub for WO60/WO67 FFI downcall cells: pure,"
  , "// deterministic integer helpers linked as a test .dylib. The LLVM"
  , "// modules call these directly (unsafe-downcall) or through a"
  , "// GOT-dispatch trampoline (safe-downcall) with zero casts."
  , "// WO67 adds a synchronous callback trampoline (the callee is an"
  , "// LLVM function reached by symbol name, never as a bitcast"
  , "// function-pointer operand) and exactly-once finalizer helpers"
  , "// with per-handle state, so every kernel rerun observes n=1."
  , "#include <stdint.h>"
  , "int64_t wo60_ffi_add(int64_t a, int64_t b) { return a + b; }"
  , "int64_t wo60_ffi_muladd(int64_t a, int64_t b, int64_t c) {"
  , "  return a * b + c;"
  , "}"
  , "int64_t wo67_ffi_call_cb(int64_t (*f)(int64_t), int64_t x) {"
  , "  return f(x);"
  , "}"
  , "static int64_t wo67_fin_next = 1;"
  , "static int64_t wo67_fin_live = 0;"
  , "static int64_t wo67_fin_done = 0;"
  , "int64_t wo67_fin_alloc(void) {"
  , "  int64_t h = wo67_fin_next++;"
  , "  wo67_fin_live = h;"
  , "  return h;"
  , "}"
  , "int64_t wo67_fin_touch(int64_t h) {"
  , "  return (h == wo67_fin_live) ? h : -1;"
  , "}"
  , "int64_t wo67_fin_finalize(int64_t h) {"
  , "  if (h == wo67_fin_live && h != wo67_fin_done) {"
  , "    wo67_fin_live = 0;"
  , "    wo67_fin_done = h;"
  , "    return 1;"
  , "  }"
  , "  return -1000;"
  , "}"
  ]

-- | Run the full build phase for all items.
runBuildPhase :: Config -> IO Bool
runBuildPhase cfg = do
  toolsOk <- fmap and (sequence
    [ requireFile "llvm-dis" (cfgLlvmBin cfg </> "llvm-dis")
    , requireFile "opt" (cfgLlvmBin cfg </> "opt")
    , requireFile "clang" (cfgClang cfg)
    , requireFile "native ghc" (cfgGhc cfg)
    ])
  unless toolsOk (exitWith (ExitFailure 2))
  createDirectoryIfMissing True (cfgWorkDir cfg)
  eDylib <- buildFfiLib cfg
  case eDylib of
    Left err -> do
      _ <- report "cstub dylib" False
      hPutStrLn stderr err
      return False
    Right dylib -> do
      _ <- report "cstub dylib" True
      eClock <- buildClockObj cfg
      case eClock of
        Left err -> do
          _ <- report "clock object" False
          hPutStrLn stderr err
          return False
        Right clockObj -> do
          _ <- report "clock object" True
          results <- mapM (buildAndRecord dylib clockObj) allWorkItems
          case sequence results of
            Left err -> do
              _ <- report ("build failed: " ++ err) False
              return False
            Right evs -> do
              writeFile (evidencePath (cfgWorkDir cfg))
                (unlines [ evidenceLine wi ev
                         | (wi, ev) <- zip allWorkItems evs ])
              let parityOk = and [beParity ev | ev <- evs]
                  lintOk = and [beLintRaw ev == 0 && beLintPipe ev == 0
                               | ev <- evs]
                  castOk = and [ beRawCasts ev == (0, 0, 0)
                                 && bePipeCasts ev == (0, 0, 0)
                               | ev <- evs]
                  optOk = and [ beOptRaw ev == 0 && beOptPipe ev == 0
                              | ev <- evs]
                  protoOk = and [ beProtoAgree ev == beProtoTotal ev
                                  && beProtoTotal ev > 0
                                | ev <- evs]
              _ <- report "all stdout parity" parityOk
              _ <- report "all lint clean" lintOk
              _ <- report "all zero casts" castOk
              _ <- report "all opt verify" optOk
              _ <- report "all prototype agreement" protoOk
              _ <- report "OVERALL build"
                (and [parityOk, lintOk, castOk, optOk, protoOk])
              return (and [parityOk, lintOk, castOk, optOk, protoOk])
  where
    buildAndRecord dylib clockObj wi = buildItem cfg dylib clockObj wi

-- ---------------------------------------------------------------------------
-- * Timing phase (lock released: pure measurement)
-- ---------------------------------------------------------------------------

-- | Stdout delimiter separating oracle lines from in-process timing
-- lines (the live CLR\/WasmGC protocol).
timingDelimiter :: String
timingDelimiter = "---TIMING---"

-- | Split a @--timed@ run stdout into oracle lines, the accumulation,
-- and the per-iteration nanosecond lines.
splitTimedOutput :: String -> Either String ([String], Integer, [Word64])
splitTimedOutput out = case break (== timingDelimiter) (lines out) of
  (oracle, _ : accLine : dtLines) -> do
    acc <- parseInt accLine
    dts <- mapM parseInt dtLines
    case dts of
      [] -> Left "no timing lines after ---TIMING---"
      _ -> Right (oracle, acc, dts)
  _ -> Left "missing ---TIMING--- section"
  where
    parseInt :: Read a => String -> Either String a
    parseInt s = case readMaybe s of
      Just n -> Right n
      Nothing -> Left ("non-integer timing line: " ++ show (take 60 s))

-- | Time one binary @n@ times with the @CLOCK_UPTIME_RAW@ clock.
-- The first call is an untimed warmup when @warmup@ is set; every timed
-- run must exit @0@ with stdout identical to @expected@.
-- Used for cold-e2e whole-process walls only; warm-jit uses
-- 'runTimedWarm' (in-process kernel timings).
timeBinary :: String -> FilePath -> String -> Int -> Bool -> IO (Either String [Word64])
timeBinary label app expected n warmup = do
  eWarm <- runOnce app
  case eWarm of
    Left err -> return (Left (label ++ " warmup: " ++ err))
    Right out
      | out /= expected ->
          return (Left (label ++ ": stdout drifted at warmup"))
      | otherwise -> go n []
  where
    go 0 acc = return (Right (reverse acc))
    go k acc = do
      t0 <- uptimeNS
      mres <- timeout (300 * 1000000) (readProcessWithExitCode app [] "")
      t1 <- uptimeNS
      case mres of
        Nothing -> return (Left (label ++ ": timed out after 300s"))
        Just (ExitFailure c, _out, err) ->
          return (Left (label ++ ": exit " ++ show c ++ ": " ++ take 300 err))
        Just (ExitSuccess, stdoutStr, _err)
          | stdoutStr /= expected ->
              return (Left (label ++ ": stdout drifted across blocks"))
          | otherwise -> do
              when (not warmup) (threadDelay 200000)
              go (k - 1) (t1 - t0 : acc)

-- | Mean of nanosecond samples as 'Double'.
meanNS :: [Word64] -> Double
meanNS xs = fromIntegral (sum xs) / fromIntegral (length xs)

-- | Paired warm\/cold means (nanoseconds) for one binary.
data PairedMeans = PairedMeans
  { pmWarm :: !Double
  , pmCold :: !Double
  }

-- | Run one binary @n@ times in @--timed@ mode, pooling the
-- in-process per-iteration kernel nanoseconds. Every run must exit @0@
-- with pre-delimiter oracle lines identical to @expectedLines@; only
-- the warm kernel (never fork+exec) is timed.
runTimedWarm :: String -> FilePath -> [String] -> Int
             -> IO (Either String [Word64])
runTimedWarm label app expectedLines blocks = go blocks id
  where
    go 0 acc = return (Right (acc []))
    go k acc = do
      mres <- timeout (300 * 1000000)
        (readProcessWithExitCode app ["--timed"] "")
      case mres of
        Nothing -> return (Left (label ++ ": timed out after 300s"))
        Just (ExitFailure c, _out, err) ->
          return (Left (label ++ ": exit " ++ show c ++ ": " ++ take 300 err))
        Just (ExitSuccess, out, _err) ->
          case splitTimedOutput out of
            Left err -> return (Left (label ++ ": " ++ err))
            Right (oracle, _acc, dts)
              | oracle /= expectedLines ->
                  return (Left (label ++ ": oracle drifted in timed mode"))
              | otherwise -> go (k - 1) (acc . (dts ++))

-- | Measure warm (in-process kernel timings) and cold (fresh-spawn
-- whole-process walls) means.
measurePaired :: String -> FilePath -> [String] -> String -> Int
              -> IO (Either String PairedMeans)
measurePaired label app expectedLines expected blocks = do
  eWarm <- runTimedWarm (label ++ ":warm") app expectedLines blocks
  case eWarm of
    Left err -> return (Left err)
    Right warmSamples -> do
      eCold <- timeBinary (label ++ ":cold") app expected blocks False
      case eCold of
        Left err -> return (Left err)
        Right coldSamples ->
          return (Right (PairedMeans (meanNS warmSamples) (meanNS coldSamples)))

-- | Measure cold (fresh spawns) means only; warm slots reuse the cold
-- means so downstream reporters stay total.
measureCold :: String -> FilePath -> String -> Int -> IO (Either String PairedMeans)
measureCold label app expected blocks = do
  eCold <- timeBinary (label ++ ":cold") app expected blocks False
  case eCold of
    Left err -> return (Left err)
    Right coldSamples ->
      let m = meanNS coldSamples
      in return (Right (PairedMeans m m))

-- | Timed result for one item: native vs LLVM paired means.
data TimedItem = TimedItem
  { tiItem :: !WorkItem
  , tiNative :: !PairedMeans
  , tiLlvm :: !PairedMeans
  , tiColdOnly :: !Bool
  }

timeItem :: Config -> WorkItem -> IO (Either String TimedItem)
timeItem cfg wi = do
  let dir = itemDir (cfgWorkDir cfg) wi
      label = wiKind wi ++ ":" ++ wiKey wi
        ++ (if wiKind wi == "bench" then ":" ++ wiVariant wi else "")
      nativeApp = dir </> "native-app"
      app = dir </> "app"
      cold = isColdOnly wi
  eExpected <- runOnce nativeApp
  case eExpected of
    Left err -> return (Left (label ++ ": " ++ err))
    Right expected -> do
      let expectedLines = lines expected
      eNative <- if cold
        then measureCold (label ++ ":native") nativeApp expected
          (cfgBlocks cfg)
        else measurePaired (label ++ ":native") nativeApp expectedLines
          expected (cfgBlocks cfg)
      case eNative of
        Left err -> return (Left err)
        Right nativeMeans -> do
          eLlvm <- if cold
            then measureCold (label ++ ":llvm") app expected
              (cfgBlocks cfg)
            else measurePaired (label ++ ":llvm") app expectedLines
              expected (cfgBlocks cfg)
          case eLlvm of
            Left err -> return (Left err)
            Right llvmMeans -> do
              printf "  %s native warm=%.1fms cold=%.1fms llvm warm=%.1fms cold=%.1fms%s\n"
                label (pmWarm nativeMeans / 1e6) (pmCold nativeMeans / 1e6)
                (pmWarm llvmMeans / 1e6) (pmCold llvmMeans / 1e6)
                (if cold then " (cold-only)" else "" :: String)
              return (Right (TimedItem wi nativeMeans llvmMeans cold))

classifyRatio :: Double -> String
classifyRatio r
  | r < 0.95 = "improvement"
  | r > 1.05 = "regression"
  | otherwise = "neutral"

-- | One dashboard cell entry (warm or cold).
benchCellJson :: TimedItem -> Int -> Bool -> String
benchCellJson ti blocks warm =
  "    {"
  ++ jstr "benchmark" ++ ":" ++ jstr (wiKey (tiItem ti)) ++ ","
  ++ jstr "variant" ++ ":" ++ jstr (wiVariant (tiItem ti)) ++ ","
  ++ jstr "mode" ++ ":" ++ jstr (if warm then "warm-jit" else "cold-e2e") ++ ","
  ++ jstr "runtime" ++ ":" ++ jstr "llvm_phaseb" ++ ","
  ++ jstr "blocks" ++ ":" ++ show blocks ++ ","
  ++ jstr "native_blocks" ++ ":" ++ show blocks ++ ","
  ++ jstr "jvm_blocks" ++ ":" ++ show blocks ++ ","
  ++ jstr "native_mean_ns" ++ ":" ++ show nMs ++ ","
  ++ jstr "jvm_mean_ns" ++ ":" ++ show lMs ++ ","
  ++ jstr "llvm_mean_ns" ++ ":" ++ show lMs ++ ","
  ++ jstr "ratio" ++ ":" ++ show ratio ++ ","
  ++ jstr "classification" ++ ":" ++ jstr (classifyRatio ratio)
  ++ "}"
  where
    nMs = (if warm then pmWarm else pmCold) (tiNative ti)
    lMs = (if warm then pmWarm else pmCold) (tiLlvm ti)
    ratio = lMs / nMs

-- | Dashboard bench report (@perf_dashboard.py --ingest-llvm-bench-json@).
-- Warm cells emit @warm-jit@ plus @cold-e2e@ entries; cold-only cells
-- emit @cold-e2e@ entries only.
benchReportJson :: Config -> [TimedItem] -> String
benchReportJson cfg tis =
  "{\n"
  ++ jstr "tool" ++ ":" ++ jstr "llvm-phaseb-expanded-suite" ++ ",\n"
  ++ jstr "backend" ++ ":" ++ jstr "llvm_phaseb" ++ ",\n"
  ++ jstr "runtime" ++ ":" ++ jstr "llvm_phaseb" ++ ",\n"
  ++ jstr "host" ++ ":" ++ jstr (cfgHost cfg) ++ ",\n"
  ++ jstr "blocks" ++ ":" ++ show (cfgBlocks cfg) ++ ",\n"
  ++ jstr "cells" ++ ":[\n"
  ++ joinWith ",\n" ([benchCellJson ti (cfgBlocks cfg) True
                      | ti <- tis, not (tiColdOnly ti)]
    ++ [benchCellJson ti (cfgBlocks cfg) False | ti <- tis])
  ++ "\n]\n}\n"

-- | One NoFib result entry.
nofibResultJson :: TimedItem -> String
nofibResultJson ti =
  "    {"
  ++ jstr "benchmark" ++ ":" ++ jstr (wiKey (tiItem ti)) ++ ","
  ++ jstr "category" ++ ":" ++ jstr (wiCategory (tiItem ti)) ++ ","
  ++ jstr "ok" ++ ":true,"
  ++ jstr "status" ++ ":" ++ jstr "ok (byte-identical)" ++ ","
  ++ jstr "native_ms" ++ ":" ++ show (pmWarm (tiNative ti) / 1e6) ++ ","
  ++ jstr "llvm_ms" ++ ":" ++ show (pmWarm (tiLlvm ti) / 1e6) ++ ","
  ++ jstr "ratio_jvm_native" ++ ":" ++ show ratio
  ++ "}"
  where
    ratio = pmWarm (tiLlvm ti) / pmWarm (tiNative ti)

-- | NoFib report (@perf_dashboard.py --ingest-llvm-nofib-json@).
nofibReportJson :: Config -> [TimedItem] -> String
nofibReportJson cfg tis =
  "{\n"
  ++ jstr "host" ++ ":" ++ jstr (cfgHost cfg) ++ ",\n"
  ++ jstr "environment" ++ ":{" ++ jstr "host" ++ ":"
    ++ jstr (cfgHost cfg) ++ "},\n"
  ++ jstr "backend" ++ ":" ++ jstr "llvm_phaseb" ++ ",\n"
  ++ jstr "blocks" ++ ":" ++ show (cfgBlocks cfg) ++ ",\n"
  ++ jstr "results" ++ ":[\n"
  ++ joinWith ",\n" (map nofibResultJson tis)
  ++ "\n]\n}\n"

-- | Run the timing phase and write both dashboard JSON reports.
runTimingPhase :: Config -> IO Bool
runTimingPhase cfg = do
  let benchItems = [wi | wi <- allWorkItems, wiKind wi == "bench"]
      nofibItems = [wi | wi <- allWorkItems, wiKind wi == "nofib"]
  eBench <- mapM (timeItem cfg) benchItems
  eNofib <- mapM (timeItem cfg) nofibItems
  case (sequence eBench, sequence eNofib) of
    (Right benchTimed, Right nofibTimed) -> do
      writeFile (benchSummaryWorkPath (cfgWorkDir cfg))
        (benchReportJson cfg benchTimed)
      writeFile (nofibSummaryWorkPath (cfgWorkDir cfg))
        (nofibReportJson cfg nofibTimed)
      putStrLn ("wrote " ++ benchSummaryWorkPath (cfgWorkDir cfg))
      putStrLn ("wrote " ++ nofibSummaryWorkPath (cfgWorkDir cfg))
      _ <- report "timing complete" True
      return True
    (Left err, _) -> do
      _ <- report ("timing failed: " ++ err) False
      return False
    (_, Left err) -> do
      _ <- report ("timing failed: " ++ err) False
      return False
