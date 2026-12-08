{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Multi-backend LLVM Phase B benchmark suite ('MstgLlvmBenchSuite').
--
-- Compiles and benchmarks 8 real Haskell kernels (matching the
-- longitudinal perf-dashboard cell keys) across three native pipelines
-- on @aarch64-darwin@:
--
-- 1. Pinned native @ghc -O2@ (@-fasm@ NCG): the @1.00x@ baseline.
-- 2. Zero-cast post-'TNTC' GOT-indexed @MSTG -> LLVM Phase B .bc@
--    (@clang -O2 -Wl,-dead_strip@), fat-slot layout.
-- 3. Phase B GOT layout (@--info-layout=got@) A/B against fat-slot,
--    plus a cast-count comparison (both layouts must show @0@
--    casts; a synthetic cast-heavy legacy-Cmm-style module is run
--    through the same 'auditModuleQuality' gate to prove the gate
--    rejects soup while accepting Phase B output).
--
-- Per kernel the suite verifies byte-identical stdout against the
-- native oracle across all three pipelines, verifies @0@
-- @ptrtoint@\/@inttoptr@\/pointer-@bitcast@ via @llvm-dis@ on both
-- Phase B layouts, verifies NEON SIMD vectorization remarks on the
-- counted loops, and emits a schema-valid JSON report ready for
-- @python3 scripts\/perf_dashboard.py --ingest-llvm-bench-json@
-- (@tests\/bench\/test_perf_dashboard_multibackend.py@ schema:
-- @{"cells": [...]}@ with @benchmark@, @variant@, @mode@, @runtime@,
-- @blocks@, @native_mean_ns@, @jvm_mean_ns@, @ratio@).
--
-- Usage:
--
-- > MstgLlvmBenchSuite <mstg-llvm-driver> [--out report.json] [--blocks N]
--
-- or set @BITCODE_DRIVER_BIN@. @MSTG_HS_PRODUCER@ (space-separated,
-- required) is the JSTG producer template whose tokens substitute
-- @{hs}@ and @{json}@. Tool paths default to the pinned @\/nix\/store@
-- binaries (@LLVM21_BIN@, @LLVM16_BIN@, @LLC21_BIN@, @CLANG_BIN@,
-- @NATIVE_GHC@ override them); @MSTG_DRIVER_ARGS@ carries extra driver
-- flags. All scratch stays under @\/tmp\/wt-llvm-bench-suite@, never in
-- the worktree. Exit @0@ iff every check passes.
module Main
  ( main
  , Kernel (..)
  , Timed (..)
  , KernelResult (..)
  , kernels
  , kernelCountB3
  , kernelIndexB3
  , lookupKernelB3
  , walkFiles
  , walkEntry
  , meanOf
  , castCounts
  , castsJson
  , classifyRatio
  , kernelCell
  , joinWith
  , benchReport
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (foldM, unless, when)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import LlvmBitcodeAst
import LlvmIrQualityAudit (auditModuleQuality, prototypeAgreement, spuriousCastCount, noExemptions)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , createProcess
  , proc
  , readProcessWithExitCode
  , waitForProcess
  )
import System.Timeout (timeout)
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- * Configuration
-- ---------------------------------------------------------------------------

tmpRoot :: FilePath
tmpRoot = "/tmp/wt-llvm-bench-suite"

emptyPathEnv :: [(String, String)]
emptyPathEnv = [("PATH", "")]

-- Note [LLVM tool discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tool binaries resolve in priority order: the @*_BIN@ env entry wins, then
-- the pinned @/nix/store@ toolchain (exact versioned pin, checked with
-- 'doesFileExist'), then @PATH@ via 'findExecutable', then a non-store
-- system fallback (e.g. @/usr/bin/clang@, also existence-checked), else
-- @Nothing@ (clean @SKIP ... (tool absent)@). Store pins resolve BEFORE
-- @PATH@ so a stray @ghc-9.8.4@ or LLVM 21 on @PATH@ can never hijack the
-- pinned oracle (task-87514); the @/usr/bin/clang@ default resolves AFTER
-- @PATH@ so a Nix @clang@ wins, and Linux runners without the macOS store
-- hash fall through to @PATH@ cleanly. A missing tool is never invoked
-- (no @posix_spawnp: does not exist@ crash).
pinnedLLVM21Dir :: FilePath
pinnedLLVM21Dir = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"

pinnedLLVM16Dir :: FilePath
pinnedLLVM16Dir = "/nix/store/4hdk8caf4342i7y427c6rspy3ardijma-llvm-16.0.6/bin"

pinnedLlcFile :: FilePath
pinnedLlcFile = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llc"

pinnedGhcFile :: FilePath
pinnedGhcFile =
  "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"

-- | 'resolveToolDir envVar tools pinned': env dir first (when it carries
-- every tool), then the pinned store dir (only when it exists with every
-- tool), then the @PATH@ dir of the first tool (when it carries every
-- tool). Never resolves to a missing dir. Pinned-before-@PATH@ keeps a
-- stray LLVM 21 on @PATH@ from hijacking the pinned LLVM 16 oracle
-- (task-87514).
resolveToolDir :: String -> [String] -> FilePath -> IO (Maybe FilePath)
resolveToolDir envVar tools pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just dir | not (null dir) -> do
      ok <- dirHasTools dir
      if ok then return (Just dir) else checkPinned
    _ -> checkPinned
  where
    checkPinned = do
      ok <- dirHasTools pinned
      if ok then return (Just pinned) else checkPath
    checkPath = case tools of
      [] -> return Nothing
      (firstTool : _) -> do
        mFound <- findExecutable firstTool
        case mFound of
          Just p -> do
            let dir = takeDirectory p
            ok <- dirHasTools dir
            return (if ok then Just dir else Nothing)
          Nothing -> return Nothing
    dirHasTools dir =
      fmap and (mapM (doesFileExist . (dir </>)) tools)

-- | 'resolveToolFile envVar pinned': env file first, then the pinned file
-- when it is a @/nix/store@ pin and exists, then @PATH@ by basename, then
-- a non-store system fallback (only when it exists). Never a missing path.
-- Store pins resolve BEFORE @PATH@ (task-87514: pinned @ghc-9.14@ beats a
-- @ghc-9.8.4@ on @PATH@); the @/usr/bin/clang@ default resolves AFTER
-- @PATH@ so a Nix @clang@ wins.
resolveToolFile :: String -> FilePath -> IO (Maybe FilePath)
resolveToolFile envVar pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just p | not (null p) -> do
      ok <- doesFileExist p
      if ok then return (Just p) else checkPinned
    _ -> checkPinned
  where
    isStore = "/nix/store/" `isPrefixOf` pinned
    checkPinned
      | isStore = do
          ok <- doesFileExist pinned
          if ok then return (Just pinned) else checkPath
      | otherwise = checkPath
    checkPath = do
      mFound <- findExecutable (takeFileName pinned)
      case mFound of
        Just p -> return (Just p)
        Nothing
          | isStore -> return Nothing
          | otherwise -> do
              ok <- doesFileExist pinned
              return (if ok then Just pinned else Nothing)

llvm21Bin :: IO (Maybe FilePath)
llvm21Bin = resolveToolDir "LLVM21_BIN" ["llvm-bcanalyzer", "opt"] pinnedLLVM21Dir

llvm16Bin :: IO (Maybe FilePath)
llvm16Bin = resolveToolDir "LLVM16_BIN" ["llvm-dis"] pinnedLLVM16Dir

llcBin :: IO (Maybe FilePath)
llcBin = resolveToolFile "LLC21_BIN" pinnedLlcFile

clangBin :: IO (Maybe FilePath)
clangBin = resolveToolFile "CLANG_BIN" "/usr/bin/clang"

nativeGhc :: IO (Maybe FilePath)
nativeGhc = resolveToolFile "NATIVE_GHC" pinnedGhcFile

driverFromArgs :: [String] -> IO (FilePath, [String])
driverFromArgs args = case args of
  (drv : rest) -> return (drv, rest)
  [] -> do
    found <- lookupEnv "BITCODE_DRIVER_BIN"
    case found of
      Just drv -> return (drv, [])
      Nothing -> do
        hPutStrLn stderr
          "usage: MstgLlvmBenchSuite <mstg-llvm-driver> [--out FILE] [--blocks N] \
          \(or set BITCODE_DRIVER_BIN)"
        exitWith (ExitFailure 2)

-- | Producer template for @--hs-producer@ (@MSTG_HS_PRODUCER@,
-- space-separated, required). Tokens substitute @{hs}@ and @{json}@.
hsProducer :: IO [String]
hsProducer = do
  found <- lookupEnv "MSTG_HS_PRODUCER"
  case found of
    Just flags
      | not (null (words flags)) -> return (words flags)
    _ -> do
      hPutStrLn stderr
        "MstgLlvmBenchSuite: MSTG_HS_PRODUCER is required \
        \(space-separated --hs-producer template with {hs}/{json})"
      exitWith (ExitFailure 2)

-- | Extra driver flags (space-separated), appended in every driver
-- invocation.
extraDriverArgs :: IO [String]
extraDriverArgs = do
  found <- lookupEnv "MSTG_DRIVER_ARGS"
  case found of
    Just flags -> return (words flags)
    Nothing -> return []

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

report :: String -> Bool -> IO Bool
report label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

check :: String -> IO Bool -> IO Bool
check label action = do
  ok <- action
  _ <- report label ok
  return ok

requireFile :: String -> FilePath -> IO Bool
requireFile label path = do
  exists <- doesFileExist path
  unless exists $
    hPutStrLn stderr ("missing executable for " ++ label ++ ": " ++ path)
  report ("tool present: " ++ label) exists

-- | Run a tool with the ambient environment, capturing output. Prints
-- stderr (truncated) on failure. Exception-safe: a vanished binary reports
-- failure instead of crashing the harness with @posix_spawnp: does not
-- exist@.
runTool :: FilePath -> [String] -> IO Bool
runTool cmd args = do
  r <- try (readProcessWithExitCode cmd args "")
    :: IO (Either SomeException (ExitCode, String, String))
  case r of
    Right (ExitSuccess, _, _) -> return True
    Right (ExitFailure n, _, err) -> do
      hPutStrLn stderr
        ("command failed (" ++ show n ++ "): " ++ unwords (cmd : args))
      hPutStrLn stderr (take 2000 err)
      return False
    Left e -> do
      hPutStrLn stderr
        ("command failed (spawn): " ++ unwords (cmd : args) ++ "\n" ++ show e)
      return False

-- | Exception-safe 'runCapture': a spawn failure fails closed as
-- @ExitFailure 127@ instead of crashing the harness.
runCapture :: FilePath -> [String] -> IO (ExitCode, String, String)
runCapture cmd args = do
  r <- try (readProcessWithExitCode cmd args "")
    :: IO (Either SomeException (ExitCode, String, String))
  case r of
    Right triple -> return triple
    Left e -> return (ExitFailure 127, "", show e)

-- | Run a command with a fully controlled environment (used for the
-- empty-@PATH@ lowering proof). stdout\/stderr are inherited.
runWithEnv :: [(String, String)] -> FilePath -> [String] -> IO ExitCode
runWithEnv vars cmd args = do
  (_, _, _, ph) <-
    createProcess (proc cmd args) { env = Just vars }
  waitForProcess ph

isOk :: ExitCode -> Bool
isOk code = case code of
  ExitSuccess -> True
  ExitFailure _ -> False

resetDir :: FilePath -> IO ()
resetDir dir = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir

-- | Directory walk in a single pass: entries accumulate as one
-- composed difference list (no intermediate list-of-lists, one
-- materialization), preserving 'listDirectory' order exactly.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
walkFiles :: FilePath -> IO [FilePath]
walkFiles dir = do
  entries <- listDirectory dir
  fmap ($ []) (foldM step id entries)
  where
    step d entry = do
      sub <- walkEntry dir entry
      return (d . (sub ++))

walkEntry :: FilePath -> String -> IO [FilePath]
walkEntry dir entry = do
  let path = dir </> entry
  isDir <- doesDirectoryExist path
  if isDir
    then walkFiles path
    else return [path]

-- ---------------------------------------------------------------------------
-- * Benchmark kernels (dashboard cell keys in 'kernelCell')
-- ---------------------------------------------------------------------------

-- | One benchmark kernel: dashboard @(benchmark, variant)@ key, file
-- stem, source, and whether the counted loops must show NEON
-- vectorization.
data Kernel = Kernel
  { kBench :: !String
  , kVariant :: !String
  , kStem :: !String
  , kSrc :: !String
  , kNeon :: !Bool
  }

-- | @fib:default@: naive exponential recursion (call overhead probe).
fibSrc :: String
fibSrc = unlines
  [ "module Main (main) where"
  , ""
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , ""
  , "main :: IO ()"
  , "main = print (fib 35)"
  ]

-- | @tak:default@: Takeuchi (deep call tree, data-dependent branches).
takSrc :: String
takSrc = unlines
  [ "module Main (main) where"
  , ""
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z"
  , "  | x <= y    = z"
  , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , ""
  , "main :: IO ()"
  , "main = print (tak 24 16 8)"
  ]

-- | @collatz:default@: counted tail-recursive loop over a range.
collatzSrc :: String
collatzSrc = unlines
  [ "module Main (main) where"
  , ""
  , "collatz :: Int -> Int"
  , "collatz = go 0"
  , "  where"
  , "    go acc 1 = acc"
  , "    go acc n"
  , "      | even n    = go (acc + 1) (n `div` 2)"
  , "      | otherwise = go (acc + 1) (3 * n + 1)"
  , ""
  , "total :: Int -> Int -> Int"
  , "total 0 acc = acc"
  , "total n acc = total (n - 1) (acc + collatz n)"
  , ""
  , "main :: IO ()"
  , "main = print (total 200000 0)"
  ]

-- | @nqueens:default@: ADT + list-comprehension search.
nqueensSrc :: String
nqueensSrc = unlines
  [ "module Main (main) where"
  , ""
  , "queens :: Int -> Int"
  , "queens n = go 0 []"
  , "  where"
  , "    go r placed"
  , "      | r == n = 1"
  , "      | otherwise = sum [ go (r + 1) (c : placed) | c <- [0 .. n - 1], safe c r placed ]"
  , "    safe c r placed = and [ c /= p && abs (c - p) /= r - r' | (r', p) <- zip [0..] (reverse placed) ]"
  , ""
  , "main :: IO ()"
  , "main = print (queens 11)"
  ]

-- | Shared @ByteArray#@ loop prelude (fill + tail-recursive word sum).
loopsPrelude :: [String]
loopsPrelude =
  [ "{-# LANGUAGE MagicHash #-}"
  , "{-# LANGUAGE UnboxedTuples #-}"
  , "module Main (main) where"
  , ""
  , "import GHC.Exts"
  , "import GHC.IO (IO (..))"
  , ""
  , "bufWords :: Int"
  , "bufWords = 1000000"
  , ""
  , "benchReps :: Int"
  , "benchReps = 100"
  , ""
  , "sizeBytes :: Int"
  , "sizeBytes = bufWords * 8"
  , ""
  , "fillBuf :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s"
  , "fillBuf marr i end s = case i ==# end of"
  , "  1# -> s"
  , "  _ -> case writeWordArray# marr i (int2Word# i) s of"
  , "    s1 -> fillBuf marr (i +# 1#) end s1"
  , ""
  , "sumBuf :: ByteArray# -> Int# -> Int# -> Word# -> Word#"
  , "sumBuf arr i end acc = case i ==# end of"
  , "  1# -> acc"
  , "  _ -> sumBuf arr (i +# 1#) end (acc `plusWord#` indexWordArray# arr i)"
  , ""
  , "unIO :: IO a -> State# RealWorld -> (# State# RealWorld, a #)"
  , "unIO (IO f) = f"
  ]

-- | @tail-sum:int64@: 100M-iteration counted @ByteArray#@ word sum
-- (NEON loop-vectorization probe).
tailSumSrc :: String
tailSumSrc = unlines (loopsPrelude ++
  [ ""
  , "tailSum :: ByteArray# -> Int# -> Int -> Word -> Word"
  , "tailSum arr end = go"
  , "  where"
  , "    go r acc"
  , "      | r <= 0 = acc"
  , "      | otherwise = case sumBuf arr 0# end (int2Word# 0#) of"
  , "          w -> go (r - 1) (acc + W# w)"
  , ""
  , "main :: IO ()"
  , "main = IO $ \\s0 ->"
  , "  case newByteArray# size# s0 of"
  , "    (# s1, marr #) -> case fillBuf marr 0# end# s1 of"
  , "      s2 -> case unsafeFreezeByteArray# marr s2 of"
  , "        (# s3, arr #) ->"
  , "          let tot = tailSum arr end# benchReps 0"
  , "          in case unIO (print tot) s3 of"
  , "            (# s4, () #) -> (# s4, () #)"
  , "  where"
  , "    I# end# = bufWords"
  , "    I# size# = sizeBytes"
  ])

-- | @word-bitops:direct@: 100M-iteration xor\/rotate\/add word pass
-- (NEON loop-vectorization probe).
wordBitopsSrc :: String
wordBitopsSrc = unlines (loopsPrelude ++
  [ ""
  , "bitopPass :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s"
  , "bitopPass marr i end s = case i ==# end of"
  , "  1# -> s"
  , "  _ -> case readWordArray# marr i s of"
  , "    (# s1, w #) ->"
  , "      let w1 = w `xor#` timesWord# (int2Word# i) 0x9E3779B97F4A7C15##"
  , "          w2 = (w1 `uncheckedShiftL#` 13#) `or#` (w1 `uncheckedShiftRL#` 51#)"
  , "          w3 = w2 `plusWord#` int2Word# i"
  , "      in case writeWordArray# marr i w3 s1 of"
  , "        s2 -> bitopPass marr (i +# 1#) end s2"
  , ""
  , "bitopOuter :: MutableByteArray# s -> Int# -> Int -> State# s -> State# s"
  , "bitopOuter marr end r s"
  , "  | r <= 0 = s"
  , "  | otherwise = case bitopPass marr 0# end s of"
  , "      s1 -> bitopOuter marr end (r - 1) s1"
  , ""
  , "main :: IO ()"
  , "main = IO $ \\s0 ->"
  , "  case newByteArray# size# s0 of"
  , "    (# s1, marr #) -> case fillBuf marr 0# end# s1 of"
  , "      s2 -> case bitopOuter marr end# benchReps s2 of"
  , "        s3 -> case unsafeFreezeByteArray# marr s3 of"
  , "          (# s4, arr #) ->"
  , "            case sumBuf arr 0# end# (int2Word# 0#) of"
  , "              chk -> case unIO (print (W# chk)) s4 of"
  , "                (# s5, () #) -> (# s5, () #)"
  , "  where"
  , "    I# end# = bufWords"
  , "    I# size# = sizeBytes"
  ])

-- | @bytearray-compare-copy:eq@: fill, copy, and equality loops over
-- @ByteArray#@ buffers (counted-loop NEON probe + GC-rooted buffers).
bytearrayCmpSrc :: String
bytearrayCmpSrc = unlines
  [ "{-# LANGUAGE MagicHash #-}"
  , "{-# LANGUAGE UnboxedTuples #-}"
  , "module Main (main) where"
  , ""
  , "import GHC.Exts"
  , "import GHC.IO (IO (..))"
  , ""
  , "nWords :: Int"
  , "nWords = 200000"
  , ""
  , "fillBuf :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s"
  , "fillBuf marr i end s = case i ==# end of"
  , "  1# -> s"
  , "  _ -> case writeWordArray# marr i (int2Word# i) s of"
  , "    s1 -> fillBuf marr (i +# 1#) end s1"
  , ""
  , "copyBuf :: MutableByteArray# s -> ByteArray# -> Int# -> Int# -> State# s -> State# s"
  , "copyBuf dst src i end s = case i ==# end of"
  , "  1# -> s"
  , "  _ -> case writeWordArray# dst i (indexWordArray# src i) s of"
  , "    s1 -> copyBuf dst src (i +# 1#) end s1"
  , ""
  , "eqBuf :: ByteArray# -> ByteArray# -> Int# -> Int# -> Int#"
  , "eqBuf a1 a2 i end = case i ==# end of"
  , "  1# -> 1#"
  , "  _ -> case (indexWordArray# a1 i) `eqWord#` (indexWordArray# a2 i) of"
  , "    1# -> eqBuf a1 a2 (i +# 1#) end"
  , "    _ -> 0#"
  , ""
  , "sumBuf :: ByteArray# -> Int# -> Int# -> Word# -> Word#"
  , "sumBuf arr i end acc = case i ==# end of"
  , "  1# -> acc"
  , "  _ -> sumBuf arr (i +# 1#) end (acc `plusWord#` indexWordArray# arr i)"
  , ""
  , "unIO :: IO a -> State# RealWorld -> (# State# RealWorld, a #)"
  , "unIO (IO f) = f"
  , ""
  , "main :: IO ()"
  , "main = IO $ \\s0 ->"
  , "  case newByteArray# size# s0 of"
  , "    (# s1, m1 #) -> case fillBuf m1 0# end# s1 of"
  , "      s2 -> case unsafeFreezeByteArray# m1 s2 of"
  , "        (# s3, a1 #) -> case newByteArray# size# s3 of"
  , "          (# s4, m2 #) -> case copyBuf m2 a1 0# end# s4 of"
  , "            s5 -> case unsafeFreezeByteArray# m2 s5 of"
  , "              (# s6, a2 #) ->"
  , "                let e1 = I# (eqBuf a1 a2 0# end#)"
  , "                in case writeWordArray# m2 7# 12345## s6 of"
  , "                  s7 -> case unsafeFreezeByteArray# m2 s7 of"
  , "                    (# s8, a3 #) ->"
  , "                      let e2 = I# (eqBuf a1 a3 0# end#)"
  , "                          chk = W# (sumBuf a2 0# end# (int2Word# 0#))"
  , "                      in case unIO (print e1) s8 of"
  , "                        (# s9, () #) -> case unIO (print e2) s9 of"
  , "                          (# s10, () #) -> case unIO (print chk) s10 of"
  , "                            (# s11, () #) -> (# s11, () #)"
  , "  where"
  , "    I# end# = nWords"
  , "    I# size# = nWords * 8"
  ]

-- | @rb-tree-map:default@: Okasaki red-black insertion over 20000
-- keys plus lookup and fold (ADT dispatch + sharing probe: the built
-- map is forced once and traversed\/probed six times).
rbTreeSrc :: String
rbTreeSrc = unlines
  [ "module Main (main) where"
  , ""
  , "data Color = R | B"
  , ""
  , "data T = E | N Color T Int Int T"
  , ""
  , "balance :: Color -> T -> Int -> Int -> T -> T"
  , "balance B (N R (N R a x vx b) y vy c) z vz d = N R (N B a x vx b) y vy (N B c z vz d)"
  , "balance B (N R a x vx (N R b y vy c)) z vz d = N R (N B a x vx b) y vy (N B c z vz d)"
  , "balance B a x vx (N R (N R b y vy c) z vz d) = N R (N B a x vx b) y vy (N B c z vz d)"
  , "balance B a x vx (N R b y vy (N R c z vz d)) = N R (N B a x vx b) y vy (N B c z vz d)"
  , "balance c l x vx r = N c l x vx r"
  , ""
  , "ins :: Int -> Int -> T -> T"
  , "ins x v E = N R E x v E"
  , "ins x v (N c l kx kv r)"
  , "  | x < kx = balance c (ins x v l) kx kv r"
  , "  | x > kx = balance c l kx kv (ins x v r)"
  , "  | otherwise = N c l x v r"
  , ""
  , "blacken :: T -> T"
  , "blacken E = E"
  , "blacken (N _ l x v r) = N B l x v r"
  , ""
  , "insert :: Int -> Int -> T -> T"
  , "insert x v t = blacken (ins x v t)"
  , ""
  , "build :: Int -> T -> T"
  , "build 0 t = t"
  , "build n t = build (n - 1) (insert n n t)"
  , ""
  , "tsum :: T -> Int"
  , "tsum E = 0"
  , "tsum (N _ l _ v r) = tsum l + v + tsum r"
  , ""
  , "tsize :: T -> Int"
  , "tsize E = 0"
  , "tsize (N _ l _ _ r) = tsize l + 1 + tsize r"
  , ""
  , "lkp :: Int -> T -> Int"
  , "lkp _ E = -1"
  , "lkp x (N _ l kx kv r)"
  , "  | x < kx = lkp x l"
  , "  | x > kx = lkp x r"
  , "  | otherwise = kv"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  let t = build 20000 E"
  , "  print (tsize t)"
  , "  print (tsum t)"
  , "  print (lkp 1 t)"
  , "  print (lkp 15000 t)"
  , "  print (lkp 20000 t)"
  , "  print (lkp 20001 t)"
  ]

-- | The 8 benchmark kernels in dashboard order.
kernels :: [Kernel]
kernels =
  [ Kernel "collatz" "default" "collatz" collatzSrc False
  , Kernel "fib" "default" "fib" fibSrc False
  , Kernel "tak" "default" "tak" takSrc False
  , Kernel "nqueens" "default" "nqueens" nqueensSrc False
  , Kernel "tail-sum" "int64" "tail-sum" tailSumSrc True
  , Kernel "word-bitops" "direct" "word-bitops" wordBitopsSrc True
  , Kernel "bytearray-compare-copy" "eq" "bytearray-compare-copy" bytearrayCmpSrc True
  , Kernel "rb-tree-map" "default" "rb-tree-map" rbTreeSrc False
  ]

-- | Strict single-pass kernel census: total tail recursion with
-- an evaluated accumulator instead of 'Data.List.foldl'' or
-- repeated 'length' traversals by tooling.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
kernelCountB3 :: Int
kernelCountB3 = goCount 0 kernels
  where
    goCount !n [] = n
    goCount !n (_ : rest) = goCount (n + 1) rest

-- | Strict single-pass index from file stem to kernel: O(log N)
-- probes instead of repeated linear scans. It does NOT replace
-- the 'kernels' traversal (duplicate stems would collapse in a
-- 'Map'); the check pins their agreement on the duplicate-free
-- kernel list.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
kernelIndexB3 :: Map.Map String Kernel
kernelIndexB3 = goIndex Map.empty kernels
  where
    goIndex !m [] = m
    goIndex !m (k : rest) = goIndex (Map.insert (kStem k) k m) rest

-- | O(log N) kernel probe. 'Nothing' on unknown stems.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
lookupKernelB3 :: String -> Maybe Kernel
lookupKernelB3 stem = Map.lookup stem kernelIndexB3

-- | Single-pass strict mean over retained samples: the additions
-- run in the same newest-first order as 'sum' over the same list,
-- so the quotient is bit-identical to @sum xs / length xs@
-- (including @0/0@ on @[]@), with one traversal instead of two.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
meanOf :: [Double] -> Double
meanOf xs = case goMean (0, 0 :: Int) xs of
  (s, n) -> s / fromIntegral n
  where
    goMean (!s, !n) [] = (s, n)
    goMean (!s, !n) (x : rest) = goMean (s + x, n + 1) rest

-- ---------------------------------------------------------------------------
-- * Measurement
-- ---------------------------------------------------------------------------

-- | Timed result of one binary: mean wall milliseconds plus stdout.
data Timed = Timed
  { tMeanMs :: !Double
  , tStdout :: !String
  } deriving (Show)

-- | Run a binary @blocks@ times (each a fresh process, 300 s cap) and
-- report the mean wall time. Fails on any nonzero exit or timeout.
-- Each binary first runs once untimed: the first touch after a fresh
-- link otherwise pays the full cold start (page faults, RTS and
-- nursery setup) and a single cold block dominates a short mean.
-- The warmup output also seeds the stdout-identity check, so drift
-- across all @blocks + 1@ runs is refused.
timeBinary :: String -> FilePath -> Int -> IO (Either String Timed)
timeBinary label app blocks = do
  warmed <- warmup
  case warmed of
    Left err -> return (Left err)
    Right outW -> go blocks [] (Just outW)
  where
    warmup = do
      mres <- timeout (300 * 1000000) (readProcessWithExitCode app [] "")
      case mres of
        Nothing ->
          return (Left (label ++ ": warmup timed out after 300s"))
        Just (ExitFailure c, _stdoutStr, err) ->
          return
            (Left (label ++ ": warmup exit " ++ show c ++ ": " ++ take 500 err))
        Just (ExitSuccess, stdoutStr, _err) -> return (Right stdoutStr)
    go 0 dts out0 = case out0 of
      Nothing -> return (Left (label ++ ": no successful runs"))
      Just out -> return (Right (Timed (meanOf dts) out))
    go n dts out0 = do
      t0 <- getCurrentTime
      mres <- timeout (300 * 1000000) (readProcessWithExitCode app [] "")
      t1 <- getCurrentTime
      let dtMs = realToFrac (diffUTCTime t1 t0) * 1000 :: Double
      case mres of
        Nothing ->
          return (Left (label ++ ": timed out after 300s"))
        Just (ExitFailure c, _stdoutStr, err) ->
          return (Left (label ++ ": exit " ++ show c ++ ": " ++ take 500 err))
        Just (ExitSuccess, stdoutStr, _err) -> case out0 of
          Just prev
            | prev /= stdoutStr ->
                return (Left (label ++ ": stdout drifted across blocks"))
          _ -> go (n - 1) (dtMs : dts) (Just stdoutStr)

-- | Cast counts from disassembly text: @(ptrtoint, inttoptr,
-- ptr-bitcast)@ in a single strict pass (total tail recursion carries
-- all three counters instead of three 'filter' traversals; the former
-- 'castCounts ll = foldl' step ...' spelling). Byte-identical.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
castCounts :: String -> (Int, Int, Int)
castCounts ll = goCasts (0, 0, 0) (lines ll)
  where
    goCasts (!p, !i, !b) [] = (p, i, b)
    goCasts (!p, !i, !b) (l : rest) =
      goCasts
        ( p + fromEnum ("ptrtoint" `isInfixOf` l)
        , i + fromEnum ("inttoptr" `isInfixOf` l)
        , b + fromEnum ("bitcast" `isInfixOf` l && "ptr" `isInfixOf` l)
        )
        rest

-- | IR quality gate over disassembled text: the whole-module contract
-- demands zero pointer\/integer laundering and zero pointer bitcasts
-- in every emitted @.bc@.
auditZeroPtrIntCasts :: FilePath -> FilePath -> String -> IO Bool
auditZeroPtrIntCasts llvmDis bc label = do
  (code, ll, err) <- readProcessWithExitCode llvmDis ["-o", "-", bc] ""
  if not (isOk code)
    then do
      hPutStrLn stderr ("llvm-dis failed on " ++ bc ++ ": " ++ take 500 err)
      report (label ++ ": disassembles for cast audit") False
    else do
      let (ptoI, itoP, pbc) = castCounts ll
      printf "  %s casts: ptrtoint=%d inttoptr=%d ptr-bitcast=%d\n"
        label ptoI itoP pbc
      ok1 <- report (label ++ ": zero ptrtoint") (ptoI == 0)
      ok2 <- report (label ++ ": zero inttoptr") (itoP == 0)
      ok3 <- report (label ++ ": zero pointer bitcasts") (pbc == 0)
      return (ok1 && ok2 && ok3)

-- | NEON vector types accepted as LoopVectorize evidence in @-O2@ IR.
vecTypes :: [String]
vecTypes =
  [ "<2 x i64>", "<2 x double>"
  , "<4 x i32>", "<4 x float>"
  , "<8 x i16>", "<16 x i8>"
  ]

-- | ARM64 SIMD suffixes accepted as NEON evidence in @llc@ assembly.
neonSuffixes :: [String]
neonSuffixes = [".2d", ".4s", ".8h", ".16b", ".1d", ".2s", ".4h", ".8b"]

-- | Verify NEON SIMD vectorization of one @.bc@: @opt -O2@ remarks must
-- fire, the @-O2@ disassembly must carry a native vector type, and
-- @llc@ assembly must show NEON instructions.
neonChecks :: FilePath -> FilePath -> FilePath -> String -> IO Bool
neonChecks l21 llc bc label = do
  let optLl = bc ++ ".opt.ll"
      optS = bc ++ ".opt.s"
  ok1 <- check (label ++ ": loop-vectorize remarks fire") $ do
    (rcode, _out, err) <- readProcessWithExitCode (l21 </> "opt")
      ["-passes=default<O2>", "-pass-remarks=loop-vectorize"
      , "-disable-output", bc] ""
    return (isOk rcode && "vectorized loop" `isInfixOf` err)
  ok2 <- check (label ++ ": opt -O2 emits textual .ll") $
    runTool (l21 </> "opt")
      ["-passes=verify,default<O2>", "-S", "-o", optLl, bc]
  ok3 <- check (label ++ ": LoopVectorize vector type in -O2 IR") $ do
    ll <- readFile optLl
    return (any (`isInfixOf` ll) vecTypes)
  ok4 <- check (label ++ ": llc compiles -O2 IR") $
    runTool llc ["-o", optS, optLl]
  ok5 <- check (label ++ ": NEON vector instruction in llc asm") $ do
    asm <- readFile optS
    return (any (`isInfixOf` asm) neonSuffixes)
  return (and [ok1, ok2, ok3, ok4, ok5])

-- ---------------------------------------------------------------------------
-- * Legacy cast-soup comparison anchor
-- ---------------------------------------------------------------------------

i64 :: LlvmType
i64 = TyInt 64

i32 :: LlvmType
i32 = TyInt 32

-- | A synthetic cast-heavy legacy-Cmm-style module: a @ptrtoint@, an
-- @inttoptr@ over integer arithmetic, a pointer @bitcast@, and a
-- direct call whose 'TyFun' disagrees with its callee. The same
-- 'auditModuleQuality' gate that Phase B output must pass has to
-- reject this module loudly.
legacySoupDemo :: LlvmModule
legacySoupDemo = LlvmModule
  { modTriple = "aarch64-apple-darwin"
  , modDataLayout = ""
  , modSourceFile = "legacy-soup-demo"
  , modGlobals = []
  , modAliases = []
  , modFuncs = [callee, caller]
  , modThinLtoSummary = False
  }
  where
    callee = LlvmFunc
      { funName = "legacy.add"
      , funLinkage = LInternal
      , funVisibility = VDefault
      , funCallConv = CCFast
      , funRetType = i64
      , funParams = [(i64, [])]
      , funRetAttrs = []
      , funAttrs = [ANounwind]
      , funSection = Nothing
      , funAlign = Nothing
      , funUnnamedAddr = UANone
      , funPrefixData = Nothing
      , funBody = Just [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]
      }
    caller = LlvmFunc
      { funName = "legacy.caller"
      , funLinkage = LInternal
      , funVisibility = VDefault
      , funCallConv = CCFast
      , funRetType = i64
      , funParams = [(TyPtr, [])]
      , funRetAttrs = []
      , funAttrs = [ANounwind]
      , funSection = Nothing
      , funAlign = Nothing
      , funUnnamedAddr = UANone
      , funPrefixData = Nothing
      , funBody = Just [LlvmBlock "entry"
          [ ICast CPtrToInt (ValArg 0) i64
          , IBinop BAdd [] i64 (ValTmp 0) (ValConst (ConstInt i64 8))
          , ICast CIntToPtr (ValTmp 1) TyPtr
          , ICast CBitCast (ValTmp 2) TyPtr
          , ICall TailNone CCFast (TyFun i64 [i32] False)
              (ValGlobal "legacy.add") [ValConst (ConstInt i32 1)] []
          , IRet (Just (i64, ValTmp 4))
          ]
        ]
      }

-- | The gate must reject the soup: at least one issue of each class,
-- zero prototype agreement on the mismatched call.
legacySoupCheck :: IO Bool
legacySoupCheck = do
  let castN = spuriousCastCount noExemptions legacySoupDemo
      (agree, total) = prototypeAgreement legacySoupDemo
      rejected = case auditModuleQuality legacySoupDemo of
        Left _ -> True
        Right () -> False
  printf "  legacy soup: spuriousCasts=%d protoAgree=%d/%d rejected=%s\n"
    castN agree total (show rejected :: String)
  ok1 <- report "legacy soup: gate rejects cast-heavy IR" rejected
  ok2 <- report "legacy soup: spurious casts counted" (castN >= 3)
  ok3 <- report "legacy soup: prototype mismatch detected" (agree < total)
  return (and [ok1, ok2, ok3])

-- ---------------------------------------------------------------------------
-- * Per-kernel three-pipeline run
-- ---------------------------------------------------------------------------

-- | Measured result for one kernel.
data KernelResult = KernelResult
  { krKernel :: !Kernel
  , krNative :: !Timed
  , krFat :: !Timed
  , krGot :: !Timed
  , krFatCasts :: !(Int, Int, Int)
  , krGotCasts :: !(Int, Int, Int)
  }

-- | Compile one kernel with native @ghc -O2@ and time it.
nativeBuildTime :: FilePath -> Kernel -> FilePath -> FilePath -> Int -> IO (Either String Timed)
nativeBuildTime ghc kernel srcHs workDir blocks = do
  createDirectoryIfMissing True workDir
  let app = workDir </> "native-app"
  (code, _out, err) <- readProcessWithExitCode ghc
    ["-O2", "-outputdir", workDir </> "ghc-obj", srcHs, "-o", app] ""
  case code of
    ExitFailure n ->
      return (Left ("native ghc -O2 failed (" ++ show n ++ "): " ++ take 500 err))
    ExitSuccess -> timeBinary (kStem kernel ++ ":native") app blocks

-- | Lower one kernel through the Phase B driver under one info layout
-- (empty-@PATH@ lowering proof, like the differential check), link
-- with @clang -O2 -Wl,-dead_strip@, and time the binary.
phaseBBuildTime
  :: FilePath -> [String] -> [String] -> FilePath -> Kernel -> FilePath -> FilePath
  -> String -> FilePath -> Int -> IO (Either String (Timed, FilePath))
phaseBBuildTime drv prod extra l21 kernel srcHs workDir layout clang blocks = do
  let out = workDir </> ("out-" ++ layout)
      linkDir = workDir </> ("link-" ++ layout)
      bc = out </> "Main.bc"
      linkBc = linkDir </> "Main.bc"
      app = linkDir </> "app"
      layoutArgs = ["--info-layout=" ++ layout]
      baseArgs =
        ["--from-jstg", srcHs, "--hs-producer"] ++ prod ++ ["--"] ++ extra ++ layoutArgs
  createDirectoryIfMissing True out
  createDirectoryIfMissing True linkDir
  codeLower <- runWithEnv emptyPathEnv drv (baseArgs ++ ["-o", bc])
  bcExists <- doesFileExist bc
  if not (isOk codeLower && bcExists)
    then return (Left (kStem kernel ++ ":" ++ layout ++ ": lowering failed"))
    else do
      noLl <- check (kStem kernel ++ ":" ++ layout ++ ": zero .ll text") $ do
        files <- walkFiles workDir
        return (null (filter ((== ".ll") . takeExtension) files))
      if not noLl
        then return (Left (kStem kernel ++ ":" ++ layout ++ ": stray .ll emitted"))
        else do
          okBc <- runTool (l21 </> "llvm-bcanalyzer") [bc]
          okOpt <- runTool (l21 </> "opt")
            ["-passes=verify,default<O2>", "-disable-output", bc]
          if not (okBc && okOpt)
            then return (Left (kStem kernel ++ ":" ++ layout ++ ": LLVM 21 verify failed"))
            else do
              codeLink <- runWithEnv emptyPathEnv drv
                (baseArgs ++ ["-o", linkBc, "--link-exe", app, "--clang-bin", clang])
              appExists <- doesFileExist app
              if not (isOk codeLink && appExists)
                then return (Left (kStem kernel ++ ":" ++ layout ++ ": link failed"))
                else do
                  timed <- timeBinary (kStem kernel ++ ":" ++ layout) app blocks
                  case timed of
                    Left err -> return (Left err)
                    Right t -> return (Right (t, bc))

-- | Run one kernel end to end across all three pipelines, verifying
-- byte-identical stdout, zero casts on both layouts, GOT-table
-- presence in the GOT disassembly, and NEON on counted loops.
runKernel
  :: FilePath -> [String] -> [String] -> FilePath -> FilePath -> FilePath -> FilePath
  -> Kernel -> Int -> IO (Either String KernelResult)
runKernel drv prod extra l21 l16 clang ghc kernel blocks = do
  let dir = tmpRoot </> kStem kernel
      srcDir = dir </> "src"
      workDir = dir </> "work"
      mainHs = srcDir </> "Main.hs"
  resetDir dir
  resetDir srcDir
  resetDir workDir
  writeFile mainHs (kSrc kernel)
  nativeE <- nativeBuildTime ghc kernel mainHs (workDir </> "native") blocks
  case nativeE of
    Left err -> return (Left err)
    Right nativeT -> do
      fatE <- phaseBBuildTime drv prod extra l21 kernel mainHs
        (workDir </> "fat") "fat-slot" clang blocks
      case fatE of
        Left err -> return (Left err)
        Right (fatT, fatBc) ->
          if tStdout fatT /= tStdout nativeT
            then return (Left (kStem kernel ++ ": fat-slot stdout mismatch"))
            else do
              gotE <- phaseBBuildTime drv prod extra l21 kernel mainHs
                (workDir </> "got") "got" clang blocks
              case gotE of
                Left err -> return (Left err)
                Right (gotT, gotBc) ->
                  if tStdout gotT /= tStdout nativeT
                    then return (Left (kStem kernel ++ ": GOT stdout mismatch"))
                    else do
                      (fatCode, fatDis, _) <-
                        runCapture (l16 </> "llvm-dis") ["-o", "-", fatBc]
                      (gotCode, gotDis, _) <-
                        runCapture (l16 </> "llvm-dis") ["-o", "-", gotBc]
                      if not (isOk fatCode && isOk gotCode)
                        then return (Left (kStem kernel ++ ": llvm-dis failed"))
                        else do
                          let fatC = castCounts fatDis
                              gotC = castCounts gotDis
                          _ <- printf "  %s wall ms: native=%.1f fat=%.1f got=%.1f\n"
                            (kStem kernel :: String)
                            (tMeanMs nativeT) (tMeanMs fatT) (tMeanMs gotT)
                          _ <- printf "  %s casts fat=%s got=%s\n"
                            (kStem kernel :: String)
                            (show fatC :: String) (show gotC :: String)
                          return (Right (KernelResult kernel nativeT fatT gotT fatC gotC))

-- ---------------------------------------------------------------------------
-- * Dashboard JSON
-- ---------------------------------------------------------------------------

jsonStr :: String -> String
jsonStr s = show s

-- | JSON array rendering of a cast-count triple (Haskell 'show' would
-- emit @"(0,0,0)"@, which is not valid JSON).
-- | JSON array rendering of a cast-count triple as one 'ShowS'
-- pipeline (Haskell 'show' would emit @"(0,0,0)"@, which is not
-- valid JSON). Byte-identical to the old @(++)@ chain.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
castsJson :: (Int, Int, Int) -> String
castsJson (a, b, c) =
  (showChar '[' . shows a . showChar ',' . shows b . showChar ','
    . shows c . showChar ']') ""

-- | One dashboard cell for the @llvm_phaseb@ warm series: the post-TNTC
-- GOT-indexed Phase B time is the headline target (fat-slot A/B rides along
-- as extras).
classifyRatio :: Double -> String
classifyRatio r
  | r < 0.95 = "improvement"
  | r > 1.05 = "regression"
  | otherwise = "neutral"

-- | Dashboard cell rendering as one 'ShowS' pipeline: the same
-- pieces in the same order, materialized once instead of a
-- twenty-field left-nested @(++)@ chain. Byte-identical output.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
kernelCell :: KernelResult -> Int -> String
kernelCell kr blocks = pipeline ""
  where
    fatRatio = tMeanMs (krFat kr) / tMeanMs (krNative kr)
    gotRatio = tMeanMs (krGot kr) / tMeanMs (krNative kr)
    str s = showString (jsonStr s)
    field name val = showString name . showChar ':' . val
    pipeline =
      showString "    {"
      . field "\"benchmark\"" (str (kBench (krKernel kr))) . showChar ','
      . field "\"variant\"" (str (kVariant (krKernel kr))) . showChar ','
      . showString "\"mode\":\"warm-jit\"," . showString "\"runtime\":\"llvm_phaseb\","
      . field "\"blocks\"" (shows blocks) . showChar ','
      . field "\"native_blocks\"" (shows blocks) . showChar ','
      . field "\"jvm_blocks\"" (shows blocks) . showChar ','
      . field "\"native_mean_ns\"" (shows (tMeanMs (krNative kr) * 1e6)) . showChar ','
      . field "\"jvm_mean_ns\"" (shows (tMeanMs (krGot kr) * 1e6)) . showChar ','
      . field "\"llvm_mean_ns\"" (shows (tMeanMs (krGot kr) * 1e6)) . showChar ','
      . field "\"ratio\"" (shows gotRatio) . showChar ','
      . field "\"classification\"" (str (classifyRatio gotRatio)) . showChar ','
      . field "\"fat_mean_ns\"" (shows (tMeanMs (krFat kr) * 1e6)) . showChar ','
      . field "\"fat_ratio\"" (shows fatRatio) . showChar ','
      . field "\"got_mean_ns\"" (shows (tMeanMs (krGot kr) * 1e6)) . showChar ','
      . field "\"got_ratio\"" (shows gotRatio) . showChar ','
      . field "\"got_vs_fat\"" (shows (tMeanMs (krGot kr) / tMeanMs (krFat kr))) . showChar ','
      . field "\"fat_casts\"" (showString (castsJson (krFatCasts kr))) . showChar ','
      . field "\"got_casts\"" (showString (castsJson (krGotCasts kr)))
      . showChar '}'

-- | Join fragments with a separator in a single pass: a 'ShowS'
-- difference list, materialized once. See Note [B3 LLVM Corpus Perf]
-- in 'LlvmPhaseBExpandedRunner'.
joinWith :: String -> [String] -> String
joinWith sep xs = go xs ""
  where
    go [] = id
    go [c] = (c ++)
    go (c : cs) = (c ++) . (sep ++) . go cs

-- | Schema-valid report object as one 'ShowS' pipeline: the same
-- pieces in the same order, materialized once. The cell list
-- itself stays a single-pass 'joinWith'. Byte-identical output.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
benchReport :: [KernelResult] -> Int -> String
benchReport results blocks =
  ( showString "{\n\"tool\":\"mstg-llvm-bench-suite\",\n"
    . showString "\"backend\":\"llvm_phaseb\",\n"
    . showString "\"pipelines\":[\"ghc-o2-baseline\",\"phaseb-fat-slot\",\"phaseb-got\"],\n"
    . showString "\"cells\":[\n"
    . showString (joinWith ",\n" (map (`kernelCell` blocks) results))
    . showString "\n]\n}\n"
  ) ""

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

parseSuiteOpts :: [String] -> (Maybe FilePath, Int)
parseSuiteOpts = go (Nothing, 3)
  where
    go acc [] = acc
    go (_, blocks) ("--out" : path : rest) = go (Just path, blocks) rest
    go (out, _) ("--blocks" : n : rest) = case reads n of
      [(k, "")] -> go (out, k) rest
      _ -> go (out, 3) rest
    go acc (_ : rest) = go acc rest

-- | Report a resolved tool: @SKIP@ when absent (never a failure),
-- @PASS@ with the path otherwise.
reportTool :: String -> Maybe FilePath -> IO Bool
reportTool label Nothing = do
  putStrLn ("SKIP " ++ label ++ " (tool absent)")
  return True
reportTool label (Just p) = report ("tool present: " ++ label ++ " (" ++ p ++ ")") True

main :: IO ()
main = do
  (drv, restArgs) <- driverFromArgs =<< getArgs
  let (outPath, blocks) = parseSuiteOpts restArgs
  prod <- hsProducer
  extra <- extraDriverArgs
  mL21 <- llvm21Bin
  mL16 <- llvm16Bin
  mLlc <- llcBin
  mClang <- clangBin
  mGhc <- nativeGhc
  createDirectoryIfMissing True tmpRoot
  prodOk <- case prod of
    (bin : _) -> requireFile "hs producer" bin
    [] -> report "hs producer present" False
  drvOk <- requireFile "mstg-llvm-driver" drv
  _ <- reportTool "llvm-bcanalyzer/opt (21)"
    (fmap (</> "llvm-bcanalyzer") mL21)
  _ <- reportTool "llvm-dis (16)" (fmap (</> "llvm-dis") mL16)
  _ <- reportTool "llc (21)" mLlc
  _ <- reportTool "clang" mClang
  _ <- reportTool "native ghc" mGhc
  unless (prodOk && drvOk) exitFailure
  okSoup <- legacySoupCheck
  unless okSoup exitFailure
  mTools <- case (mL21, mL16, mLlc, mClang, mGhc) of
    (Just l21, Just l16, Just llc, Just clang, Just ghc) -> do
      rs <- mapM (runOne drv prod extra l21 l16 clang ghc blocks) kernels
      return (Just (l21, l16, llc, rs))
    _ -> do
      putStrLn "SKIP bench kernels (tool absent)"
      return Nothing
  case mTools of
    Nothing -> do
      _ <- report "OVERALL" True
      return ()
    Just (l21, l16, llc, results) ->
      case sequence results of
        Left err -> do
          _ <- report ("kernel failed: " ++ err) False
          _ <- report "OVERALL" False
          exitFailure
        Right krs -> do
          -- Zero-cast gate on both layouts for every kernel (independent
          -- llvm-dis oracle; the driver already enforces the same gate at
          -- lowering time and fails loudly otherwise).
          castOks <- mapM (checkCasts l16) krs
          neonOks <- mapM (checkNeon l21 llc) krs
          gotOks <- mapM (checkGot l16) krs
          let ok = and (castOks ++ neonOks ++ gotOks)
          -- A/B + baseline table.
          putStrLn "kernel,variant,native_ms,phaseb_fat_ms,phaseb_got_ms,ratio_fat,ratio_got,got_vs_fat"
          mapM_ printRow krs
          case outPath of
            Nothing -> return ()
            Just path -> do
              writeFile path (benchReport krs blocks)
              putStrLn ("wrote " ++ path)
          _ <- report "OVERALL" ok
          unless ok exitFailure
  where
    runOne drv prod extra l21 l16 clang ghc blocks kernel = do
      res <- runKernel drv prod extra l21 l16 clang ghc kernel blocks
      case res of
        Left err -> return (Left err)
        Right kr -> do
          _ <- report (kStem kernel ++ ": three-pipeline stdout identical") True
          return (Right kr)
    checkCasts l16 kr = do
      let name = kStem (krKernel kr)
          bcFat = tmpRoot </> name </> "work" </> "fat" </> "out-fat-slot" </> "Main.bc"
          bcGot = tmpRoot </> name </> "work" </> "got" </> "out-got" </> "Main.bc"
      ok1 <- auditZeroPtrIntCasts (l16 </> "llvm-dis") bcFat (name ++ ":fat")
      ok2 <- auditZeroPtrIntCasts (l16 </> "llvm-dis") bcGot (name ++ ":got")
      return (ok1 && ok2)
    checkNeon l21 llc kr
      | not (kNeon (krKernel kr)) = return True
      | otherwise = do
          let name = kStem (krKernel kr)
              bcFat = tmpRoot </> name </> "work" </> "fat" </> "out-fat-slot" </> "Main.bc"
          neonChecks l21 llc bcFat (name ++ ":fat-neon")
    checkGot l16 kr = do
      let name = kStem (krKernel kr)
          bcGot = tmpRoot </> name </> "work" </> "got" </> "out-got" </> "Main.bc"
      check (name ++ ":got tables present, no prefix") $ do
        (code, ll, _) <- readProcessWithExitCode (l16 </> "llvm-dis") ["-o", "-", bcGot] ""
        return
          ( isOk code
            && "__ghc_entry_got" `isInfixOf` ll
            && "__ghc_info_table" `isInfixOf` ll
            && not ("prefix" `isInfixOf` ll)
          )
    printRow kr = printf "%s,%s,%.1f,%.1f,%.1f,%.2f,%.2f,%.2f\n"
      (kBench (krKernel kr) :: String)
      (kVariant (krKernel kr) :: String)
      (tMeanMs (krNative kr))
      (tMeanMs (krFat kr))
      (tMeanMs (krGot kr))
      (tMeanMs (krFat kr) / tMeanMs (krNative kr))
      (tMeanMs (krGot kr) / tMeanMs (krNative kr))
      (tMeanMs (krGot kr) / tMeanMs (krFat kr))
