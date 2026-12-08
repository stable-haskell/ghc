-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | 12-kernel NoFib differential harness for LLVM Phase B
-- ('MstgLlvmNofibHarness').
--
-- Compiles, verifies, benchmarks and differentially qualifies 12
-- canonical NoFib Haskell programs ('rfib', 'tak', 'primes',
-- 'queens', 'exp3_8', 'wheel_sieve1', 'digits_of_e2',
-- 'bernoulli_int', 'binary_trees', 'fannkuch_redux', 'nsieve',
-- 'spectral_treejoin', covering the @imaginary@, @spectral@ and
-- @shootout@ categories, including two multi-module @Lib.hs +
-- Main.hs@ ThinLTO programs) head-to-head against pinned native
-- @ghc -O2@ (@-fasm@).
--
-- Per program the harness enforces:
--
-- 1. empty-@PATH@ @.bc@ generation (zero external @opt@\/@llc@\/
--    @llvm-as@\/@python@ calls: the driver is pure Haskell);
-- 2. LLVM 21 @llvm-bcanalyzer@ + @opt -passes=verify,default<O2>@
--    plus LLVM 16 @llvm-dis@ survival;
-- 3. @0@ @ptrtoint@, @0@ @inttoptr@ and @0@ pointer @bitcast@ in the
--    disassembled @.bc@, plus @--info-layout=got@ split-table
--    verification (unified @__ghc_entry_got@ + @__ghc_info_table@ in
--    the entry member, zero function prefix data: post-@TNTC@);
-- 4. byte-identical stdout against native @ghc -O2@ (@"ok
--    (byte-identical)"@) with 1 untimed warmup run plus @--blocks N@
--    configurable timed runs.
--
-- The harness emits a schema-valid JSON report (@--out <path>@)
-- matching @scripts\/perf_dashboard.py --ingest-llvm-nofib-json@
-- (@tests\/bench\/test_perf_dashboard_multibackend.py@):
-- @{"host": ..., "backend": "llvm_phaseb", "results": [{"benchmark":
-- ..., "category": ..., "ok": true, "status": "ok (byte-identical)",
-- "native_ms": ..., "llvm_ms": ..., "ratio_jvm_native": ...}]}@.
--
-- Usage:
--
-- > MstgLlvmNofibHarness <mstg-llvm-driver> [--out report.json] [--blocks N]
--
-- or set @BITCODE_DRIVER_BIN@. Tool paths default to the pinned
-- @\/nix\/store@ binaries (@LLVM21_BIN@, @LLVM16_BIN@, @CLANG_BIN@),
-- @FE_BIN@ selects the pinned @ghc-jvm-frontend@ JSTG producer,
-- @NATIVE_GHC@ the pinned native @ghc -O2@ oracle, and @HOST@
-- overrides host provenance. @MSTG_DRIVER_ARGS@ carries extra driver
-- flags. All scratch stays under @\/tmp\/wt-llvm-nofib@, never in the
-- worktree. Exit @0@ iff every program passes.
{-# LANGUAGE BangPatterns #-}
module Main
  ( main
  , Program (..)
  , ProgResult (..)
  , allPrograms
  , progCountB3
  , progNameSetB3
  , memberProgB3
  , progIndexB3
  , lookupProgB3
  , walkFiles
  , walkEntry
  , countCasts
  , definesGlobal
  , meanB3
  , geoMeanB3
  , jsonStr
  , jsonStrS
  , joinWith
  , renderResult
  , renderReport
  , appendB3
  , sumCastTriplesB3
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (foldM, unless, when)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getArgs, getProgName, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , createProcess
  , proc
  , readProcessWithExitCode
  , waitForProcess
  )
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- * Configuration
-- ---------------------------------------------------------------------------

tmpRoot :: FilePath
tmpRoot = "/tmp/wt-llvm-nofib"

emptyPathEnv :: [(String, String)]
emptyPathEnv = [("PATH", "")]

minimalPathEnv :: [(String, String)]
minimalPathEnv = [("PATH", "/usr/bin:/bin")]

-- Note [LLVM tool discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tool binaries resolve in priority order: the @*_BIN@ env entry wins, then
-- the pinned @/nix/store@ toolchain (exact versioned pin, checked with
-- 'doesFileExist'), then @PATH@ via 'findExecutable', then a non-store
-- system fallback (also existence-checked), else @Nothing@ (clean
-- @SKIP ... (tool absent)@). Store pins resolve BEFORE @PATH@ so a stray
-- @ghc-9.8.4@ or LLVM 21 on @PATH@ can never hijack the pinned @ghc-9.14@
-- / LLVM 16 oracle (task-87514); non-store system defaults resolve AFTER
-- @PATH@ so a Nix toolchain wins, and Linux runners without the macOS
-- store hash fall through to @PATH@ cleanly. A missing tool is never
-- invoked (no @posix_spawnp: does not exist@ crash).
pinnedLLVM21Dir :: FilePath
pinnedLLVM21Dir = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"

pinnedLLVM16Dir :: FilePath
pinnedLLVM16Dir = "/nix/store/4hdk8caf4342i7y427c6rspy3ardijma-llvm-16.0.6/bin"

pinnedClangFile :: FilePath
pinnedClangFile =
  "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"

pinnedFeFile :: FilePath
pinnedFeFile =
  "/nix/store/l26qm2ls6ckmcpgzmxq9k4ddswa041qa-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"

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
-- @ghc-9.8.4@ on @PATH@); system defaults resolve AFTER @PATH@.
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

clangBin :: IO (Maybe FilePath)
clangBin = resolveToolFile "CLANG_BIN" pinnedClangFile

feBin :: IO (Maybe FilePath)
feBin = resolveToolFile "FE_BIN" pinnedFeFile

nativeGhc :: IO (Maybe FilePath)
nativeGhc = resolveToolFile "NATIVE_GHC" pinnedGhcFile

driverFromArgs :: String -> [String] -> IO (FilePath, [String], Maybe FilePath, Int)
driverFromArgs prog args = case args of
  (drv : rest) -> parseRest drv rest
  [] -> do
    found <- lookupEnv "BITCODE_DRIVER_BIN"
    case found of
      Just drv -> parseRest drv []
      Nothing -> do
        hPutStrLn stderr
          ("usage: " ++ prog ++ " <mstg-llvm-driver>"
            ++ " [--out FILE] [--blocks N] (or set BITCODE_DRIVER_BIN)")
        exitWith (ExitFailure 2)
  where
    parseRest drv rest = go rest Nothing 3
      where
        go [] out blocks = return (drv, [], out, blocks)
        go ("--out" : file : more) _ blocks = go more (Just file) blocks
        go ("--blocks" : n : more) out _ = case reads n of
          [(blocks, "")] | blocks > 0 -> go more out blocks
          _ -> do
            hPutStrLn stderr "--blocks needs a positive integer"
            exitWith (ExitFailure 2)
        go (flag : _) _ _ = do
          hPutStrLn stderr ("unknown flag: " ++ flag)
          exitWith (ExitFailure 2)

-- | Extra driver flags (space-separated), appended in every driver
-- invocation.
extraDriverArgs :: IO [String]
extraDriverArgs = do
  found <- lookupEnv "MSTG_DRIVER_ARGS"
  case found of
    Just flags -> return (words flags)
    Nothing -> return []

-- | ASCII blank predicate for host-name scrubbing: an explicit
-- disjunction, never an 'elem' scan over a literal. Single-pass
-- trims stay linear; see Note [B3 LLVM Corpus Perf] in
-- 'LlvmPhaseBExpandedRunner'.
isSpaceByte :: Char -> Bool
isSpaceByte c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

-- | Host provenance: @HOST@ override, else @<arch>-<os>@.
hostName :: IO String
hostName = do
  found <- lookupEnv "HOST"
  case found of
    Just host | not (null host) -> return host
    _ -> do
      (codeM, arch, _) <- readProcessWithExitCode "uname" ["-m"] ""
      (codeS, sys, _) <- readProcessWithExitCode "uname" ["-s"] ""
      let archName = if isOk codeM then trim arch else "unknown"
          osName = if isOk codeS then normalizeOs (trim sys) else "unknown"
      return (archName ++ "-" ++ osName)
  where
    trim = dropWhileEnd isSpaceByte . dropWhile isSpaceByte
    dropWhileEnd p = reverse . dropWhile p . reverse
    normalizeOs sys = case sys of
      "Darwin" -> "darwin"
      "Linux" -> "linux"
      other -> map toLowerAscii other
    toLowerAscii c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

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
-- * IR-quality gates (per program, over disassembled text)
-- ---------------------------------------------------------------------------

-- | Count @ptrtoint@, @inttoptr@ and pointer @bitcast@ lines in a
-- single strict pass: total tail recursion carries all three
-- counters (the former 'countCasts ll = foldl' step ...' spelling),
-- instead of three 'filter' traversals.
-- Byte-identical counts. See Note [B3 LLVM Corpus Perf] in
-- 'LlvmPhaseBExpandedRunner'.
countCasts :: String -> (Int, Int, Int)
countCasts ll = goCasts (0, 0, 0) (lines ll)
  where
    goCasts (!p, !i, !b) [] = (p, i, b)
    goCasts (!p, !i, !b) (l : rest) =
      goCasts
        ( p + fromEnum ("ptrtoint" `isInfixOf` l)
        , i + fromEnum ("inttoptr" `isInfixOf` l)
        , b + fromEnum ("bitcast" `isInfixOf` l && "ptr" `isInfixOf` l)
        )
        rest

-- | True iff some line defines (not declares) the named global.
-- The @"\@name ="@ prefix is built once (a single shared thunk)
-- instead of once per scanned line.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
definesGlobal :: String -> String -> Bool
definesGlobal ll name = any isDef (lines ll)
  where
    prefix = "@" ++ name ++ " ="
    isDef l = prefix `isPrefixOf` dropWhile (== ' ') l
      && not ("external" `isInfixOf` l)

-- ---------------------------------------------------------------------------
-- * Kernels
-- ---------------------------------------------------------------------------

-- | One NoFib program: benchmark label, dashboard category, module
-- sources (@Main@ is the entry module), and whether to link with
-- ThinLTO (the two multi-module programs).
data Program = Program
  { pBench :: !String
  , pCategory :: !String
  , pModules :: ![(String, String)]
  , pThinLTO :: !Bool
  }

rfibSrc :: String
rfibSrc = unlines
  [ "module Main (main) where"
  , ""
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , ""
  , "main :: IO ()"
  , "main = print (fib 32)"
  ]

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

primesSrc :: String
primesSrc = unlines
  [ "module Main (main) where"
  , ""
  , "sieve :: [Int] -> [Int]"
  , "sieve (p : xs) = p : sieve (go xs)"
  , "  where"
  , "    go [] = []"
  , "    go (x : rest)"
  , "      | x - (x `div` p) * p == 0 = go rest"
  , "      | otherwise = x : go rest"
  , "sieve [] = []"
  , ""
  , "primes :: [Int]"
  , "primes = sieve [2 ..]"
  , ""
  , "takeN :: Int -> [Int] -> [Int]"
  , "takeN 0 _ = []"
  , "takeN _ [] = []"
  , "takeN n (x : xs) = x : takeN (n - 1) xs"
  , ""
  , "sumList :: [Int] -> Int"
  , "sumList [] = 0"
  , "sumList (x : xs) = x + sumList xs"
  , ""
  , "main :: IO ()"
  , "main = print (sumList (takeN 2000 primes))"
  ]

queensLibSrc :: String
queensLibSrc = unlines
  [ "module Lib (queens) where"
  , ""
  , "queens :: Int -> Int"
  , "queens n = go 0 []"
  , "  where"
  , "    go r placed"
  , "      | r == n = 1"
  , "      | otherwise = sum [ go (r + 1) (c : placed) | c <- [0 .. n - 1], safe c r placed ]"
  , "    safe c r placed = and [ c /= p && abs (c - p) /= r - r' | (r', p) <- zip [0..] (reverse placed) ]"
  ]

queensMainSrc :: String
queensMainSrc = unlines
  [ "module Main (main) where"
  , ""
  , "import Lib (queens)"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  print (queens 10)"
  , "  print (queens 9)"
  ]

expSrc :: String
expSrc = unlines
  [ "module Main (main) where"
  , ""
  , "power :: Int -> Int -> Int"
  , "power _ 0 = 1"
  , "power b e = b * power b (e - 1)"
  , ""
  , "main :: IO ()"
  , "main = print (power 3 18)"
  ]

wheelSrc :: String
wheelSrc = unlines
  [ "module Main (main) where"
  , ""
  , "sieve :: [Int] -> [Int]"
  , "sieve (p : xs) = p : sieve (go xs)"
  , "  where"
  , "    go [] = []"
  , "    go (x : rest)"
  , "      | x - (x `div` p) * p == 0 = go rest"
  , "      | otherwise = x : go rest"
  , "sieve [] = []"
  , ""
  , "primes :: [Int]"
  , "primes = sieve [2 ..]"
  , ""
  , "isPrime :: Int -> Bool"
  , "isPrime x = check primes"
  , "  where"
  , "    check (p : ps)"
  , "      | p * p > x = True"
  , "      | x - (x `div` p) * p == 0 = False"
  , "      | otherwise = check ps"
  , "    check [] = True"
  , ""
  , "countPrimes :: Int -> Int"
  , "countPrimes n = go 3 1"
  , "  where"
  , "    go x c"
  , "      | x > n = c"
  , "      | isPrime x = go (x + 2) (c + 1)"
  , "      | otherwise = go (x + 2) c"
  , ""
  , "main :: IO ()"
  , "main = print (countPrimes 200000)"
  ]

digitsSrc :: String
digitsSrc = unlines
  [ "module Main (main) where"
  , ""
  , "fact :: Int -> Int"
  , "fact 0 = 1"
  , "fact n = n * fact (n - 1)"
  , ""
  , "term :: Int -> Int"
  , "term n = 1000000000000000 `div` fact n"
  , ""
  , "go :: Int -> Int -> Int"
  , "go 21 acc = acc"
  , "go n acc = go (n + 1) (acc + term n)"
  , ""
  , "main :: IO ()"
  , "main = print (go 0 0)"
  ]

bernoulliSrc :: String
bernoulliSrc = unlines
  [ "module Main (main) where"
  , ""
  , "bgcd :: Int -> Int -> Int"
  , "bgcd a b"
  , "  | b == 0 = a"
  , "  | otherwise = bgcd b (a - (a `div` b) * b)"
  , ""
  , "absInt :: Int -> Int"
  , "absInt x"
  , "  | x < 0 = 0 - x"
  , "  | otherwise = x"
  , ""
  , "norm :: Int -> Int -> [Int]"
  , "norm n d ="
  , "  let g = bgcd (absInt n) (absInt d)"
  , "      n1 = n `div` g"
  , "      d1 = d `div` g"
  , "  in if d1 < 0 then [0 - n1, 0 - d1] else [n1, d1]"
  , ""
  , "addF :: [Int] -> [Int] -> [Int]"
  , "addF [n1, d1] [n2, d2] = norm (n1 * d2 + n2 * d1) (d1 * d2)"
  , "addF _ _ = [0, 1]"
  , ""
  , "scaleF :: Int -> [Int] -> [Int]"
  , "scaleF k [n, d] = norm (k * n) d"
  , "scaleF _ _ = [0, 1]"
  , ""
  , "choose :: Int -> Int -> Int"
  , "choose n k = go n 0 1"
  , "  where"
  , "    go _ i acc"
  , "      | i >= k = acc"
  , "      | otherwise = go (n - 1) (i + 1) (acc * n `div` (i + 1))"
  , ""
  , "bnum :: [Int] -> Int"
  , "bnum (n : _) = n"
  , "bnum [] = 0"
  , ""
  , "bden :: [Int] -> Int"
  , "bden (_ : d : _) = d"
  , "bden _ = 1"
  , ""
  , "bernoulli :: Int -> [Int]"
  , "bernoulli 0 = [1, 1]"
  , "bernoulli m ="
  , "  let s = goSum 0 [0, 1]"
  , "  in norm (0 - bnum s) ((m + 1) * bden s)"
  , "  where"
  , "    goSum k acc"
  , "      | k >= m = acc"
  , "      | otherwise = goSum (k + 1) (addF acc (scaleF (choose (m + 1) k) (bernoulli k)))"
  , ""
  , "printEach :: [Int] -> IO ()"
  , "printEach [] = return ()"
  , "printEach (x : xs) = print x >> printEach xs"
  , ""
  , "flatten :: [[Int]] -> [Int]"
  , "flatten [] = []"
  , "flatten ([n, d] : rest) = n : d : flatten rest"
  , "flatten (_ : rest) = flatten rest"
  , ""
  , "bernoullis :: Int -> [[Int]]"
  , "bernoullis 21 = []"
  , "bernoullis n = bernoulli n : bernoullis (n + 1)"
  , ""
  , "main :: IO ()"
  , "main = printEach (flatten (bernoullis 0))"
  ]

binaryTreesLibSrc :: String
binaryTreesLibSrc = unlines
  [ "module Lib (Tree(..), buildTree, checkTree) where"
  , ""
  , "data Tree = Leaf Int | Node Tree Tree"
  , ""
  , "buildTree :: Int -> Int -> Tree"
  , "buildTree d x"
  , "  | d <= 0 = Leaf x"
  , "  | otherwise = Node (buildTree (d - 1) (2 * x - 1)) (buildTree (d - 1) (2 * x))"
  , ""
  , "checkTree :: Tree -> Int"
  , "checkTree (Leaf x) = x"
  , "checkTree (Node l r) = checkTree l + checkTree r"
  ]

binaryTreesMainSrc :: String
binaryTreesMainSrc = unlines
  [ "module Main (main) where"
  , ""
  , "import Lib (buildTree, checkTree)"
  , ""
  , "loop :: Int -> Int -> Int"
  , "loop 0 acc = acc"
  , "loop n acc = loop (n - 1) (acc + checkTree (buildTree 12 n))"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  print (checkTree (buildTree 14 0))"
  , "  print (loop 50 0)"
  ]

fannkuchSrc :: String
fannkuchSrc = unlines
  [ "module Main (main) where"
  , ""
  , "picks :: [Int] -> [(Int, [Int])]"
  , "picks [] = []"
  , "picks (x : xs) = (x, xs) : [ (y, x : ys) | (y, ys) <- picks xs ]"
  , ""
  , "perms :: [Int] -> [[Int]]"
  , "perms [] = [[]]"
  , "perms xs = [ y : ps | (y, ys) <- picks xs, ps <- perms ys ]"
  , ""
  , "takeN :: Int -> [Int] -> [Int]"
  , "takeN 0 _ = []"
  , "takeN _ [] = []"
  , "takeN n (x : xs) = x : takeN (n - 1) xs"
  , ""
  , "dropN :: Int -> [Int] -> [Int]"
  , "dropN 0 xs = xs"
  , "dropN _ [] = []"
  , "dropN n (_ : xs) = dropN (n - 1) xs"
  , ""
  , "reverseList :: [Int] -> [Int]"
  , "reverseList [] = []"
  , "reverseList (x : xs) = append (reverseList xs) [x]"
  , ""
  , "append :: [Int] -> [Int] -> [Int]"
  , "append [] ys = ys"
  , "append (x : xs) ys = x : append xs ys"
  , ""
  , "countFlips :: [Int] -> Int"
  , "countFlips xs = go xs 0"
  , "  where"
  , "    go (0 : _) c = c"
  , "    go l@(k : _) c = go (append (reverseList (takeN (k + 1) l)) (dropN (k + 1) l)) (c + 1)"
  , "    go [] c = c"
  , ""
  , "mapFlips :: [[Int]] -> [Int]"
  , "mapFlips [] = []"
  , "mapFlips (p : ps) = countFlips p : mapFlips ps"
  , ""
  , "maxList :: [Int] -> Int"
  , "maxList (x : xs) = go xs x"
  , "  where"
  , "    go [] m = m"
  , "    go (y : ys) m"
  , "      | y > m = go ys y"
  , "      | otherwise = go ys m"
  , "maxList [] = 0"
  , ""
  , "sumList :: [Int] -> Int"
  , "sumList [] = 0"
  , "sumList (x : xs) = x + sumList xs"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  let ps = perms [0 .. 8]"
  , "      fs = mapFlips ps"
  , "  print (maxList fs)"
  , "  print (sumList fs)"
  ]

nsieveSrc :: String
nsieveSrc = unlines
  [ "{-# LANGUAGE MagicHash #-}"
  , "{-# LANGUAGE UnboxedTuples #-}"
  , "module Main (main) where"
  , ""
  , "import GHC.Exts"
  , "import GHC.IO (IO (..))"
  , ""
  , "unIO :: IO a -> State# RealWorld -> (# State# RealWorld, a #)"
  , "unIO (IO f) = f"
  , ""
  , "fillBuf :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s"
  , "fillBuf marr i end s = case i ==# end of"
  , "  1# -> s"
  , "  _ -> case writeWordArray# marr i (int2Word# 0#) s of"
  , "    s1 -> fillBuf marr (i +# 1#) end s1"
  , ""
  , "markMults :: MutableByteArray# s -> Int# -> Int# -> Int# -> State# s -> State# s"
  , "markMults marr j step end s = case j >=# end of"
  , "  1# -> s"
  , "  _ -> case writeWordArray# marr j (int2Word# 1#) s of"
  , "    s1 -> markMults marr (j +# step) step end s1"
  , ""
  , "markLoop :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s"
  , "markLoop marr i end s = case i >=# end of"
  , "  1# -> s"
  , "  _ -> case readWordArray# marr i s of"
  , "    (# s1, w #) -> case w `eqWord#` (int2Word# 0#) of"
  , "      1# -> markLoop marr (i +# 1#) end (markMults marr (i +# i) i end s1)"
  , "      _ -> markLoop marr (i +# 1#) end s1"
  , ""
  , "countPrimes :: ByteArray# -> Int# -> Int# -> Int# -> Int#"
  , "countPrimes arr i end acc = case i >=# end of"
  , "  1# -> acc"
  , "  _ -> case indexWordArray# arr i `eqWord#` (int2Word# 0#) of"
  , "    1# -> countPrimes arr (i +# 1#) end (acc +# 1#)"
  , "    _ -> countPrimes arr (i +# 1#) end acc"
  , ""
  , "main :: IO ()"
  , "main = IO $ \\s0 ->"
  , "  case newByteArray# size# s0 of"
  , "    (# s1, marr #) -> case fillBuf marr 0# end# s1 of"
  , "      s2 -> case markLoop marr 2# end# s2 of"
  , "        s3 -> case unsafeFreezeByteArray# marr s3 of"
  , "          (# s4, arr #) -> case countPrimes arr 2# end# 0# of"
  , "            c1# -> case unIO (print (I# c1#)) s4 of"
  , "              (# s5, () #) -> case newByteArray# size# s5 of"
  , "                (# s6, marr2 #) -> case fillBuf marr2 0# end# s6 of"
  , "                  s7 -> case markLoop marr2 2# end# s7 of"
  , "                    s8 -> case unsafeFreezeByteArray# marr2 s8 of"
  , "                      (# s9, arr2 #) -> case countPrimes arr2 2# end# 0# of"
  , "                        c2# -> case unIO (print (I# c2#)) s9 of"
  , "                          (# s10, () #) -> (# s10, () #)"
  , "  where"
  , "    I# end# = 1000000"
  , "    I# size# = 8000000"
  ]

treejoinSrc :: String
treejoinSrc = unlines
  [ "module Main (main) where"
  , ""
  , "data Tree = Empty | Node Int Tree Tree"
  , ""
  , "build :: Int -> Int -> Tree"
  , "build lo hi"
  , "  | lo > hi = Empty"
  , "  | otherwise = Node mid (build lo (mid - 1)) (build (mid + 1) hi)"
  , "  where"
  , "    mid = (lo + hi) `div` 2"
  , ""
  , "join :: Tree -> Tree -> Tree"
  , "join Empty t = t"
  , "join t Empty = t"
  , "join (Node x l r) t = Node x l (join r t)"
  , ""
  , "size :: Tree -> Int"
  , "size Empty = 0"
  , "size (Node _ l r) = 1 + size l + size r"
  , ""
  , "check :: Tree -> Int"
  , "check Empty = 0"
  , "check (Node x l r) = x + check l + check r"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  let t = join (build 1 200000) (build 200001 400000)"
  , "  print (size t)"
  , "  print (check t)"
  ]

-- | The 12-kernel campaign in benchmark order.
allPrograms :: [Program]
allPrograms =
  [ Program "rfib" "imaginary" [("Main", rfibSrc)] False
  , Program "tak" "imaginary" [("Main", takSrc)] False
  , Program "primes" "imaginary" [("Main", primesSrc)] False
  , Program "queens" "imaginary"
      [("Lib", queensLibSrc), ("Main", queensMainSrc)] True
  , Program "exp3_8" "imaginary" [("Main", expSrc)] False
  , Program "wheel_sieve1" "imaginary" [("Main", wheelSrc)] False
  , Program "digits_of_e2" "imaginary" [("Main", digitsSrc)] False
  , Program "bernoulli_int" "imaginary" [("Main", bernoulliSrc)] False
  , Program "binary_trees" "spectral"
      [("Lib", binaryTreesLibSrc), ("Main", binaryTreesMainSrc)] True
  , Program "fannkuch_redux" "shootout" [("Main", fannkuchSrc)] False
  , Program "nsieve" "shootout" [("Main", nsieveSrc)] False
  , Program "spectral_treejoin" "spectral" [("Main", treejoinSrc)] False
  ]

-- | Strict single-pass program census: total tail recursion with
-- an evaluated accumulator instead of 'Data.List.foldl'' or
-- repeated 'length' traversals by tooling.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
progCountB3 :: Int
progCountB3 = goCount 0 allPrograms
  where
    goCount !n [] = n
    goCount !n (_ : rest) = goCount (n + 1) rest

-- | Strict single-pass program-name set: O(log N) membership
-- probes instead of repeated list 'elem' scans.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
progNameSetB3 :: Set String
progNameSetB3 = goSet Set.empty allPrograms
  where
    goSet !s [] = s
    goSet !s (p : rest) = goSet (Set.insert (pBench p) s) rest

-- | O(log N) membership probe over 'progNameSetB3'.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
memberProgB3 :: String -> Bool
memberProgB3 name = Set.member name progNameSetB3

-- | Strict single-pass index from benchmark name to program:
-- O(log N) probes instead of repeated linear scans. It does NOT
-- replace the 'allPrograms' traversal (duplicate names would
-- collapse in a 'Map'); the check pins their agreement on the
-- duplicate-free program list.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
progIndexB3 :: Map.Map String Program
progIndexB3 = goIndex Map.empty allPrograms
  where
    goIndex !m [] = m
    goIndex !m (p : rest) = goIndex (Map.insert (pBench p) p m) rest

-- | O(log N) program probe. 'Nothing' on unknown names.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
lookupProgB3 :: String -> Maybe Program
lookupProgB3 name = Map.lookup name progIndexB3

-- | Single-pass splice of chunk lists: total tail recursion builds
-- the same difference-list composition, applied once, so every chunk
-- is copied exactly once instead of once per preceding @(++)@.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
appendB3 :: [[a]] -> [a]
appendB3 chunks = goAppend id chunks
  where
    goAppend d [] = d []
    goAppend d (xs : rest) = goAppend (d . (xs ++)) rest

-- ---------------------------------------------------------------------------
-- * Per-program pipeline
-- ---------------------------------------------------------------------------

-- | One row of the JSON report.
data ProgResult = ProgResult
  { rBench :: !String
  , rCategory :: !String
  , rOk :: !Bool
  , rStatus :: !String
  , rNativeMs :: !Double
  , rLlvmMs :: !Double
  , rRatio :: !Double
  } deriving (Eq, Show)

-- | Time one executable run in milliseconds.
timeRun :: FilePath -> IO (ExitCode, String, Double)
timeRun app = do
  t0 <- getCurrentTime
  (code, stdoutStr, _) <- runCapture app []
  t1 <- getCurrentTime
  let dtMs = realToFrac (diffUTCTime t1 t0) * 1000 :: Double
  return (code, stdoutStr, dtMs)

-- | Single-pass strict mean: the additions run in the same
-- left-to-right order as 'sum' over the same list, so the quotient
-- is bit-identical to @sum xs / length xs@ (including @0/0@ on
-- @[]@), with one traversal instead of two.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
meanB3 :: [Double] -> Double
meanB3 xs = case goMean (0, 0 :: Int) xs of
  (s, n) -> s / fromIntegral n
  where
    goMean (!s, !n) [] = (s, n)
    goMean (!s, !n) (x : rest) = goMean (s + x, n + 1) rest

-- | Single-pass strict geometric mean: @log@ accumulates in the
-- same order as @sum (map log ...)@, so the result is
-- bit-identical to the two-pass spelling, with one traversal
-- instead of three (@map@, @sum@, @length@). @0@ on @[]@, matching
-- the old @null@ guard.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
geoMeanB3 :: [Double] -> Double
geoMeanB3 [] = 0
geoMeanB3 rs = case goGeo (0, 0 :: Int) rs of
  (s, n) -> exp (s / fromIntegral n)
  where
    goGeo (!s, !n) [] = (s, n)
    goGeo (!s, !n) (r : rest) = goGeo (s + log r, n + 1) rest

-- | Total strict sum of cast-count triples: explicit tail recursion
-- with an evaluated accumulator instead of a fold, so per-program
-- @(ptrtoint, inttoptr, ptr-bitcast)@ counts add up in one pass.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
sumCastTriplesB3 :: (Int, Int, Int) -> [(Int, Int, Int)] -> (Int, Int, Int)
sumCastTriplesB3 acc [] = acc
sumCastTriplesB3 (!a, !b, !c) ((x, y, z) : rest) =
  sumCastTriplesB3 (a + x, b + y, c + z) rest

-- | The single module of a single-module program (total: every
-- program carries at least its @Main@ entry).
onlyDoc :: [(String, FilePath)] -> FilePath
onlyDoc [(_, path)] = path
onlyDoc _ = error "MstgLlvmNofibHarness: internal: expected one module"

runProgram
  :: FilePath -> [String] -> FilePath -> FilePath -> FilePath -> FilePath
  -> FilePath -> Int -> Program -> IO ProgResult
runProgram drv extra l21 l16 clang fe ghc blocks prog = do
  let name = pBench prog
      dir = tmpRoot </> name
      srcDir = dir </> "src"
      jstgDir = dir </> "jstg"
      feObjDir = dir </> "fe-obj"
      out = dir </> "out"
      app = dir </> "app"
      nativeApp = dir </> "native-app"
      nativeObjDir = dir </> "native-obj"
      multi = length (pModules prog) > 1
      docs = [(modName, jstgDir </> modName ++ ".jstg.json")
             | (modName, _) <- pModules prog]
      bcs = [(modName, out </> modName ++ ".bc") | (modName, _) <- pModules prog]
      lls = [(modName, dir </> modName ++ ".16.ll") | (modName, _) <- pModules prog]
  resetDir dir
  mapM_ (createDirectoryIfMissing True)
    [srcDir, jstgDir, feObjDir, out, nativeObjDir]
  mapM_ (\(modName, src) -> writeFile (srcDir </> modName ++ ".hs") src)
    (pModules prog)
  let failRow status = ProgResult name (pCategory prog) False status 0 0 0
  okFe <- check (name ++ ": frontend emits per-module docs") $ do
    let srcs = [srcDir </> modName ++ ".hs" | (modName, _) <- pModules prog]
    (code, _out, err) <- readProcessWithExitCode fe
      (["--jstg-out", jstgDir, "-O2", "-no-link"
       , "-outputdir", feObjDir, "-i" ++ srcDir] ++ srcs) ""
    oks <- mapM (doesFileExist . snd) docs
    unless (isOk code && and oks) $
      hPutStrLn stderr ("frontend failed for " ++ name ++ ":\n" ++ take 2000 err)
    return (isOk code && and oks)
  if not okFe
    then return (failRow "blocked: frontend-failed")
    else do
      let genArgs
            | multi =
                appendB3
                  [ [ flag
                    | (modName, doc) <- docs
                    , flag <- ["--from-jstg-mod", modName ++ "=" ++ doc]
                    ]
                  , ["--entry-module", "Main", "--out-dir", out]
                  , ["--thinlto" | pThinLTO prog]
                  , ["--info-layout=got"]
                  ]
            | otherwise =
                ["--from-jstg", onlyDoc docs, "-o", onlyDoc bcs
                , "--info-layout=got"]
          linkArgs =
            appendB3 [genArgs, ["--link-exe", app, "--clang-bin", clang]]
      okBc <- check (name ++ ": .bc gen with empty PATH") $ do
        code <- runWithEnv emptyPathEnv drv (extra ++ genArgs)
        oks <- mapM (doesFileExist . snd) bcs
        return (isOk code && and oks)
      okNoLl <- check (name ++ ": zero .ll text under test dir") $ do
        files <- walkFiles dir
        return (null (filter ((== ".ll") . takeExtension) files))
      okVerify <- check (name ++ ": bcanalyzer + opt verify,O2") $ do
        let verifyOne bc = do
              ok1 <- runTool (l21 </> "llvm-bcanalyzer") [bc]
              ok2 <- runTool (l21 </> "opt")
                ["-passes=verify,default<O2>", "-disable-output", bc]
              return (ok1 && ok2)
        oks <- mapM verifyOne (map snd bcs)
        return (and oks)
      okDis <- check (name ++ ": llvm-dis-16 survival") $ do
        let disOne (bc, ll) =
              runTool (l16 </> "llvm-dis") ["-o", ll, bc]
        oks <- mapM disOne (zip (map snd bcs) (map snd lls))
        return (and oks)
      okCasts <- check (name ++ ": zero ptr/int casts + GOT tables") $ do
        llOk <- fmap and (mapM (doesFileExist . snd) lls)
        if not llOk
          then return False
          else do
            texts <- mapM (readFile . snd) lls
            let counts = map countCasts texts
                (nPtr, nInt, nBit) = sumCastTriplesB3 (0, 0, 0) counts
            printf "  %s casts: ptrtoint=%d inttoptr=%d ptr-bitcast=%d\n"
              name nPtr nInt nBit
            entryText <- readFile (dir </> "Main.16.ll")
            let gotOk = definesGlobal entryText "__ghc_entry_got"
                  && definesGlobal entryText "__ghc_info_table"
                prefixFree = not ("prefix" `isInfixOf` entryText)
                castsOk = nPtr == 0 && nInt == 0 && nBit == 0
            printf "  %s got=%s prefix-free=%s\n"
              name (show gotOk) (show prefixFree)
            return (castsOk && gotOk && prefixFree)
      okNative <- check (name ++ ": native ghc -O2 oracle builds") $ do
        let srcs = [srcDir </> modName ++ ".hs" | (modName, _) <- pModules prog]
        (code, _out, err) <- readProcessWithExitCode ghc
          (["-O2", "-fasm", "--make", "-outputdir", nativeObjDir
           , "-o", nativeApp] ++ srcs) ""
        unless (isOk code) $
          hPutStrLn stderr ("native build failed:\n" ++ take 2000 err)
        return (isOk code)
      okLink <- check (name ++ ": link with minimal PATH") $ do
        code <- runWithEnv minimalPathEnv drv (extra ++ linkArgs)
        appOk <- doesFileExist app
        return (isOk code && appOk)
      appOk <- doesFileExist app
      nativeOk <- doesFileExist nativeApp
      if not (and [okBc, okNoLl, okVerify, okDis, okCasts, okNative, okLink, appOk, nativeOk])
        then return (failRow "blocked: build-or-verify-failed")
        else do
          (nativeCode, nativeOut, _) <- runCapture nativeApp []
          if not (isOk nativeCode)
            then return (failRow "blocked: native-run-failed")
            else do
              (_, _, _) <- timeRun app
              llvmSamples <- mapM (\_ -> timeRun app) [1 .. blocks]
              nativeSamples <- mapM (\_ -> timeRun nativeApp) [1 .. blocks]
              let llvmOuts = [o | (code, o, _) <- llvmSamples, isOk code]
                  nativeOuts = [o | (code, o, _) <- nativeSamples, isOk code]
                  byteIdentical = not (null llvmOuts)
                    && all (== nativeOut) llvmOuts
                    && all (== nativeOut) nativeOuts
              if not byteIdentical
                then do
                  hPutStrLn stderr
                    ("stdout mismatch for " ++ name
                      ++ ": llvm=" ++ show (take 1 llvmOuts)
                      ++ " native=" ++ show nativeOut)
                  return (failRow "mismatch: stdout-differs")
                else do
                  let llvmMs = meanB3 [dt | (_, _, dt) <- llvmSamples]
                      nativeMs = meanB3 [dt | (_, _, dt) <- nativeSamples]
                      ratio = if nativeMs > 0 then llvmMs / nativeMs else 0
                  printf "  %s native=%.2fms llvm=%.2fms ratio=%.3f\n"
                    name nativeMs llvmMs ratio
                  return (ProgResult name (pCategory prog) True
                    "ok (byte-identical)" nativeMs llvmMs ratio)

-- ---------------------------------------------------------------------------
-- * JSON report
-- ---------------------------------------------------------------------------

-- | Escape a string for JSON (benchmark labels are simple ASCII, but
-- stay correct on any status text).
jsonStr :: String -> String
jsonStr text = jsonStrS text ""

-- | 'ShowS' JSON escaping: a single pass with no intermediate
-- fragments. See Note [B3 LLVM Corpus Perf] in
-- 'LlvmPhaseBExpandedRunner'.
jsonStrS :: String -> ShowS
jsonStrS text = ('"' :) . escAll text . ('"' :)
  where
    escAll [] = id
    escAll (c : cs) = escape c . escAll cs
    escape '"' = ("\\\"" ++)
    escape '\\' = ("\\\\" ++)
    escape '\n' = ("\\n" ++)
    escape '\r' = ("\\r" ++)
    escape '\t' = ("\\t" ++)
    escape other
      | other < ' ' = (printf "\\u%04x" (fromEnum other) ++)
      | otherwise = (other :)

-- | Join fragments with a separator in a single pass: a 'ShowS'
-- difference list, materialized once. See Note [B3 LLVM Corpus Perf]
-- in 'LlvmPhaseBExpandedRunner'.
joinWith :: String -> [String] -> String
joinWith sep xs = go xs ""
  where
    go [] = id
    go [c] = (c ++)
    go (c : cs) = (c ++) . (sep ++) . go cs

-- | One report row as one 'ShowS' pipeline: the same 'jsonStrS'
-- pieces in the same order, materialized once instead of a
-- seven-field left-nested @(++)@ chain. Byte-identical output.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
renderResult :: ProgResult -> String
renderResult r = pipeline ""
  where
    field name val = jsonStrS name . showString ": " . val
    pipeline =
      showChar '{'
      . field "benchmark" (jsonStrS (rBench r)) . showString ", "
      . field "category" (jsonStrS (rCategory r)) . showString ", "
      . field "ok" (showString (if rOk r then "true" else "false")) . showString ", "
      . field "status" (jsonStrS (rStatus r)) . showString ", "
      . field "native_ms" (shows (rNativeMs r)) . showString ", "
      . field "llvm_ms" (shows (rLlvmMs r)) . showString ", "
      . field "ratio_jvm_native" (shows (rRatio r))
      . showChar '}'

-- | Report object as one 'ShowS' pipeline: the same pieces in the
-- same order, materialized once. The row list itself stays a
-- single-pass 'joinWith'. Byte-identical output.
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
renderReport :: String -> [ProgResult] -> String
renderReport host results =
  ( showChar '{'
    . jsonStrS "host" . showString ": " . jsonStrS host . showString ", "
    . jsonStrS "backend" . showString ": " . jsonStrS "llvm_phaseb" . showString ", "
    . jsonStrS "results" . showString ": ["
    . showString (joinWith ", " (map renderResult results))
    . showString "]}"
  ) ""

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

-- | Report a resolved tool: @SKIP@ when absent (never a failure),
-- @PASS@ with the path otherwise.
reportTool :: String -> Maybe FilePath -> IO Bool
reportTool label Nothing = do
  putStrLn ("SKIP " ++ label ++ " (tool absent)")
  return True
reportTool label (Just p) = report ("tool present: " ++ label ++ " (" ++ p ++ ")") True

main :: IO ()
main = do
  prog <- getProgName
  args <- getArgs
  (drv, extraCLI, outPath, blocks) <- driverFromArgs prog args
  extraEnv <- extraDriverArgs
  let extra = extraCLI ++ extraEnv
  mL21 <- llvm21Bin
  mL16 <- llvm16Bin
  mClang <- clangBin
  mFe <- feBin
  mGhc <- nativeGhc
  host <- hostName
  createDirectoryIfMissing True tmpRoot
  drvOk <- requireFile "mstg-llvm-driver" drv
  unless drvOk exitFailure
  _ <- reportTool "llvm-bcanalyzer/opt (21)"
    (fmap (</> "llvm-bcanalyzer") mL21)
  _ <- reportTool "llvm-dis (16)" (fmap (</> "llvm-dis") mL16)
  _ <- reportTool "clang" mClang
  _ <- reportTool "frontend" mFe
  _ <- reportTool "native ghc oracle" mGhc
  case (mL21, mL16, mClang, mFe, mGhc) of
    (Just l21, Just l16, Just clang, Just fe, Just ghc) -> do
      printf "host: %s backend: llvm_phaseb blocks: %d programs: %d\n"
        host blocks (length allPrograms)
      results <- mapM
        (runProgram drv extra l21 l16 clang fe ghc blocks) allPrograms
      let out = case outPath of
            Just path -> path
            Nothing -> tmpRoot </> "llvm-nofib-report.json"
      writeFile out (renderReport host results ++ "\n")
      putStrLn ("wrote " ++ out)
      let passed = length (filter rOk results)
          total = length results
          ratios = [rRatio r | r <- results, rOk r]
          geo = geoMeanB3 ratios
      printf "passed %d/%d geomean %.3f\n" passed total geo
      _ <- report "OVERALL" (passed == total)
      if passed == total
        then exitSuccess
        else exitFailure
    _ -> do
      putStrLn "SKIP nofib programs (tool absent)"
      _ <- report "OVERALL" True
      exitSuccess
