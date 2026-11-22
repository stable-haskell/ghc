-- SPDX-License-Identifier: Apache-2.0
-- | @StgMultiTargetCheck@: 5-target differential suite for the direct
-- in-memory @.hs -> GHC.StgToMstg -> MstgOpt -> {JVM, CIL, ARM64, x86-64}@
-- unified pipeline (@ghc-stg-multi-target@, built from
-- @StgMultiTargetPipeline.hs@ \/ @StgMultiTargetDriver.hs@ in this
-- directory).
--
-- The suite writes 10 real Haskell @.hs@ programs (scalar recursion,
-- mutual recursion, subtraction Euclid, ADT case over computed lists,
-- first-order accumulating traversal, bit-free @nqueens8@ backtracking
-- over a placed-queens list, unboxed tuples, multi-module
-- @Lib.hs + Main.hs@) into a fresh system-temp directory. Every program
-- exports a @NOINLINE@ pure numeric @entry :: Int@ worker (unlifted
-- kernel boxed once at the edge) plus @main = print entry@. Per program
-- and @MstgOpt@ pass count (0-pass and 6-pass) the
-- suite runs the driver once with @--target=all@ from a single in-memory
-- GHC frontend pass (zero @.jstg.json@ anywhere) and verifies 6-way exact
-- output agreement:
--
-- 1. native @ghc -O2@ oracle (@main@ stdout, pinned per fixture),
-- 2. 'MstgEval' on the emitted @.bmstg@ (@entry@ value),
-- 3. live Temurin 25 @java -jar out.jar@ (@ClassFile v69@, strict verifier),
-- 4. 'PeCliVerifier' + 'CilSimOracle' on @out.dll@,
-- 5. live @aarch64-darwin@ @Mach-O@ execution (@env = Just []@; a counted
--    SKIP-PASS on any other host, never fail closed on arch),
-- 6. 'ElfVerifier' + 'PeCoffVerifier' + 'X86_64SimOracle' (unslid and
--    ASLR-slid) on the @x86_64@ @ELF@ image, plus verifier coverage of the
--    @ARM64 ELF@ image and the @x86_64 PE@ image.
--
-- Further legs: poisoned-@PATH@ (@clang@\/@ld@\/@as@\/@javac@\/@jar@\/
-- @python@\/@python3@ shims failing @exit 1@) still produces all targets
-- with zero shim hits and zero @.jstg.json@ files (@INV-COMP-006@);
-- @-O0@\/@-O1@\/@-O2@ driver levels agree; single-target @-o@ mode works;
-- negative gates fail closed; and @StgToMstgCheck@ is re-run for zero
-- regressions.
--
-- Build (mirrors the @check-stg-to-mstg@ recipe plus the x86 sim oracle;
-- @MstgToJvmClass@ pulls in @JarWriter@ via @classfile-writer@ transitively
-- only for the driver, never here):
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \\
--   -package base -package bytestring -package containers -package directory \\
--   -package filepath -package process -package unix -package array \\
--   -inative-hs/stg-to-mstg -inative-hs/mstg-ir -inative-hs/cil-writer \\
--   -inative-hs/image-writer -inative-hs/got-info-table \\
--   -inative-hs/x86_64-codegen -inative-hs/jstg-ast -inative-hs/jstg-reader \\
--   -inative-hs/jstg-input -inative-hs/jstg-cas \\
--   -main-is Main native-hs/stg-to-mstg/StgMultiTargetCheck.hs \\
--   -o stg-multi-target-check
-- @
--
-- Run: @stg-multi-target-check --driver PATH --ghc PATH [--java PATH]
-- [--stg-check PATH --stg-driver PATH] [--only NAME] [--keep-tmp]@.
module Main (main) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, catch, try)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isSuffixOf)
import System.Directory
  ( Permissions (..)
  , createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , setPermissions
  )
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Info (arch, os)
import System.IO (BufferMode (..), hPutStrLn, stderr, stdout, hSetBuffering)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import qualified CilSimOracle as Oracle
import ElfVerifier (verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..))
import MachOVerifier (verifyMachOWithGot)
import MstgAst
import MstgCodec (freezeBinary, thawBinary)
import MstgEval (EvalError (..), EvalValue (..), evalModule)
import MstgLint (LintError (..), lintErrors, lintModule)
import PeCoffVerifier (verifyPeWithGot)
import PeCoffWriter (PeArch (..), PeKind (..))
import PeCliVerifier (listMethods, maxStackVerify, verifyDll)
import X86_64SimOracle (SimResult (..), runX86ImageIO, simSlideAslr, simSlideUnslid)

-- ---------------------------------------------------------------------------
-- Counting harness (mirrors StgToMstgCheck: PASS/FAIL per assertion, exit 0
-- iff zero failures).
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally p f) -> (Tally (if ok then p + 1 else p) (if ok then f else f + 1), ()))
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

flagValue :: String -> [String] -> Maybe String
flagValue _ [] = Nothing
flagValue flag (x : rest) = case break (== '=') x of
  (name, '=' : value) | name == flag -> Just value
  _ | x == flag -> case rest of
    (value : _) | take 1 value /= "-" -> Just value
    _ -> flagValue flag rest
  _ -> flagValue flag rest

hasFlag :: String -> [String] -> Bool
hasFlag flag = any (== flag)

-- | Run an external process with a wall-clock bound. Every external
-- process in this suite goes through here ('System.Timeout' +
-- bracket-guaranteed child cleanup); expiry reports exit 124.
runBounded :: Int -> CreateProcess -> String -> IO (ExitCode, String, String)
runBounded secs cp input = do
  res <- try (timeout (secs * 1000000) (readCreateProcessWithExitCode cp input))
  case res of
    Left ex -> return (ExitFailure 127, "", "spawn failed: " ++ show (ex :: SomeException))
    Right Nothing -> return (ExitFailure 124, "", "TIMEOUT after " ++ show secs ++ "s")
    Right (Just r) -> return r

-- | Claim a fresh per-run work directory: the pinned boot @directory@
-- package has no @createTempDirectory@, so numeric suffixes are tried
-- until @createDirectory@ succeeds (one check process per workdir).
claimWorkdir :: FilePath -> String -> IO FilePath
claimWorkdir base prefix = go (0 :: Int)
  where
    go n = do
      let dir = base </> (prefix ++ "-" ++ show n)
      taken <- try (createDirectory dir) :: IO (Either SomeException ())
      case taken of
        Right () -> return dir
        Left _ -> go (n + 1)

-- | Every file under a directory, recursively.
listRec :: FilePath -> IO [FilePath]
listRec dir = do
  entries <- listDirectory dir
  fmap concat $ forM entries $ \e -> do
    let p = dir </> e
    isDir <- doesDirectoryExist p
    if isDir then listRec p else pure [p]

-- ---------------------------------------------------------------------------
-- Fixtures: 10 real .hs programs, each exporting a @NOINLINE@ pure
-- numeric @entry :: Int@ worker (top-level unlifted bindings are
-- rejected by GHC, so the unlifted kernel is boxed once at the edge)
-- plus @main = print entry@. Three backend-subset rules shape the
-- kernels: tail-position self-recursion stays under the CIL backend's
-- 64-frame bounce budget (the oracle has no dispatcher), all data
-- constructors come from other modules (GHC emits top-level worker and
-- static bindings for locally defined constructors, outside the
-- runnable subset), and no top-level function is passed as a call
-- argument (backends resolve arguments locally), so traversal kernels
-- are first-order over @Prelude@ lists.
-- ---------------------------------------------------------------------------

data Fixture = Fixture
  { fxName :: String
  , fxFiles :: [(FilePath, String)]
  , fxMain :: FilePath
  , fxExpected :: Integer
  , fxFuel :: Int
  }

fibSrc, takSrc, gcdSubSrc, tailSumSrc, mutualSrc :: String
fibSrc =
  "{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\nfib# :: Int# -> Int#\nfib# 0# = 0#\nfib# 1# = 1#\nfib# n = fib# (n -# 1#) +# fib# (n -# 2#)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (fib# 20#)\nmain :: IO ()\nmain = print entry\n"
takSrc =
  "{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\ntak# :: Int# -> Int# -> Int# -> Int#\ntak# x y z = case x <=# y of\n  1# -> z\n  _ -> tak# (tak# (x -# 1#) y z) (tak# (y -# 1#) z x) (tak# (z -# 1#) x y)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (tak# 18# 12# 6#)\nmain :: IO ()\nmain = print entry\n"
gcdSubSrc =
  "{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\ngcdSub# :: Int# -> Int# -> Int#\ngcdSub# a b = case a ==# b of\n  1# -> a\n  _ -> case a ># b of\n    1# -> gcdSub# (a -# b) b\n    _ -> gcdSub# a (b -# a)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (gcdSub# 1071# 462#)\nmain :: IO ()\nmain = print entry\n"
tailSumSrc =
  "{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\ngo# :: Int# -> Int# -> Int#\ngo# i acc = case i ># 50# of\n  1# -> acc\n  _ -> go# (i +# 1#) (acc +# i)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (go# 1# 0#)\nmain :: IO ()\nmain = print entry\n"
mutualSrc =
  "{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\neven# :: Int# -> Int#\neven# 0# = 1#\neven# n = odd# (n -# 1#)\nodd# :: Int# -> Int#\nodd# 0# = 0#\nodd# n = even# (n -# 1#)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (even# 42# +# odd# 7# *# 10#)\nmain :: IO ()\nmain = print entry\n"
adtSrc :: String
adtSrc =
  "{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\ndata IList = INil | ICons Int# IList\nsumList# :: IList -> Int#\nsumList# INil = 0#\nsumList# (ICons x xs) = x +# sumList# xs\nmkList# :: Int# -> IList\nmkList# 0# = INil\nmkList# n = ICons n (mkList# (n -# 1#))\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (sumList# (mkList# 10#))\nmain :: IO ()\nmain = print entry\n"
accumRangeSrc :: String
accumRangeSrc =
  "{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\naccRange# :: Int# -> Int# -> Int#\naccRange# n acc = case n ==# 0# of\n  1# -> acc\n  _ -> accRange# (n -# 1#) (acc +# n +# 1#)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (accRange# 10# 0#)\nmain :: IO ()\nmain = print entry\n"
nqueensSrc :: String
nqueensSrc =
  "{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\ndata IList = INil | ICons Int# IList\nsafe# :: Int# -> IList -> Int# -> Int#\nsafe# _ INil _ = 1#\nsafe# c (ICons q qs) d = case c ==# q of\n  1# -> 0#\n  _ -> case absDiff# c q ==# d of\n    1# -> 0#\n    _ -> safe# c qs (d +# 1#)\nabsDiff# :: Int# -> Int# -> Int#\nabsDiff# a b = case a -# b of\n  d -> case d <# 0# of\n    1# -> 0# -# d\n    _ -> d\nsolve# :: Int# -> Int# -> Int# -> IList -> Int#\nsolve# n c k placed = case k ==# n of\n  1# -> 1#\n  _ -> case c ==# n of\n    1# -> 0#\n    _ -> case safe# c placed 1# of\n      1# -> solve# n 0# (k +# 1#) (ICons c placed) +# solve# n (c +# 1#) k placed\n      _ -> solve# n (c +# 1#) k placed\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (solve# 8# 0# 0# INil)\nmain :: IO ()\nmain = print entry\n"
tupleSrc :: String
tupleSrc =
  "{-# LANGUAGE MagicHash #-}\n{-# LANGUAGE UnboxedTuples #-}\nimport GHC.Exts\nmkPair# :: Int# -> (# Int#, Int# #)\n{-# NOINLINE mkPair# #-}\nmkPair# n = (# n, n +# 2# #)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (case mkPair# 20# of\n  (# x, y #) -> x +# y *# 2#)\nmain :: IO ()\nmain = print entry\n"
libSrc, multiMainSrc :: String
libSrc =
  "{-# LANGUAGE MagicHash #-}\nmodule Lib (libFib#, libAdd#) where\nimport GHC.Exts\nlibFib# :: Int# -> Int#\nlibFib# 0# = 0#\nlibFib# 1# = 1#\nlibFib# n = libFib# (n -# 1#) +# libFib# (n -# 2#)\nlibAdd# :: Int# -> Int# -> Int#\nlibAdd# x y = x +# y\n"
multiMainSrc =
  "{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib (libFib#, libAdd#)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (libAdd# (libFib# 20#) 100#)\nmain :: IO ()\nmain = print entry\n"

fixtures :: [Fixture]
fixtures =
  [ Fixture "fib20" [("Fib.hs", fibSrc)] "Fib.hs" 6765 20000000
  , Fixture "tak" [("Tak.hs", takSrc)] "Tak.hs" 7 150000000
  , Fixture "gcdSub21" [("GcdSub.hs", gcdSubSrc)] "GcdSub.hs" 21 5000000
  , Fixture "tailSum" [("TailSum.hs", tailSumSrc)] "TailSum.hs" 1275 10000000
  , Fixture "mutualEvenOdd" [("Mutual.hs", mutualSrc)] "Mutual.hs" 11 5000000
  , Fixture "adtListSum" [("List.hs", adtSrc)] "List.hs" 55 5000000
  , Fixture "firstOrderAccumRange" [("AccumRange.hs", accumRangeSrc)] "AccumRange.hs" 65 30000000
  , Fixture "nqueens8" [("NQueens.hs", nqueensSrc)] "NQueens.hs" 92 100000000
  , Fixture "unboxedTuple" [("Tuple.hs", tupleSrc)] "Tuple.hs" 64 5000000
  , Fixture "multiLibMain" [("Lib.hs", libSrc), ("Main.hs", multiMainSrc)] "Main.hs" 6865 30000000
  ]

writeFixture :: FilePath -> Fixture -> IO ()
writeFixture tmp fx =
  forM_ (fxFiles fx) $ \(name, content) -> writeFile (tmp </> name) content

-- | Render an integer kernel result the way a printed program observes it.
renderIntOut :: Integer -> String
renderIntOut n = show n ++ "\n"

-- | The six @--target=all@ artifact paths for a stem directory.
jarPath, dllPath, machoPath, armElfPath, x86ElfPath, x86PePath :: FilePath -> FilePath -> FilePath
jarPath outDir stem = outDir </> stem ++ ".jar"
dllPath outDir stem = outDir </> stem ++ ".dll"
machoPath outDir stem = outDir </> stem ++ ".macho"
armElfPath outDir stem = outDir </> stem ++ ".arm64.elf"
x86ElfPath outDir stem = outDir </> stem ++ ".x86_64.elf"
x86PePath outDir stem = outDir </> stem ++ ".x86_64.exe"

bmstgPath :: FilePath -> FilePath -> String -> FilePath
bmstgPath bdir stem target = bdir </> stem ++ "." ++ target ++ ".bmstg"

allTargetNames :: [String]
allTargetNames = ["jvm-jar", "cil-dll", "arm64-macho", "arm64-elf", "x86_64-elf", "x86_64-pe"]

-- ---------------------------------------------------------------------------
-- Driver leg: one (fixture, opt) run of ghc-stg-multi-target --target=all.
-- ---------------------------------------------------------------------------

-- | Run the multi-target driver for one fixture at one MstgOpt level and
-- check every artifact plus its emitted @.bmstg@. Returns the out dir for
-- the backend legs.
driverAll
  :: IORef Tally
  -> FilePath
  -> Maybe FilePath
  -> FilePath
  -> Fixture
  -> Bool
  -> IO (Maybe (FilePath, FilePath))
driverAll ref driver libdir tmp fx useOpt = do
  let tag = fxName fx ++ (if useOpt then "-opt6" else "-opt0")
      outDir = tmp </> tag ++ "-artifacts"
      bdir = tmp </> tag ++ "-bmstg"
      stem = fxName fx
      srcs = [tmp </> f | (f, _) <- fxFiles fx]
      libArgs = maybe [] (\d -> ["--ghc-libdir", d]) libdir
      optArgs = ["--opt-mstg" | useOpt]
      args =
        ["--target=all", "--entry", "entry", "--out-dir", outDir, "--stem", stem, "--emit-bmstg", bdir, "-no-link", "-O1"]
          ++ optArgs
          ++ libArgs
          ++ srcs
  createDirectoryIfMissing True outDir
  createDirectoryIfMissing True bdir
  (code, out, err) <- runBounded 600 (proc driver args) ""
  check ref ("drv-exit " ++ tag) (code == ExitSuccess)
  unless (code == ExitSuccess) $
    hPutStrLn stderr ("driver " ++ tag ++ " failed: " ++ show code ++ "\n" ++ out ++ "\n" ++ err)
  let paths =
        [ ("jar", jarPath outDir stem, "PK")
        , ("dll", dllPath outDir stem, "MZ")
        , ("macho", machoPath outDir stem, "")
        , ("arm64-elf", armElfPath outDir stem, "")
        , ("x86_64-elf", x86ElfPath outDir stem, "")
        , ("x86_64-pe", x86PePath outDir stem, "MZ")
        ]
  forM_ paths $ \(label, path, _magic) -> do
    have <- doesFileExist path
    check ref ("drv-present " ++ tag ++ "/" ++ label) have
    when have $ do
      bytes <- BS.readFile path
      check ref ("drv-nonempty " ++ tag ++ "/" ++ label) (BS.length bytes > 8)
  -- Magic bytes per format.
  forM_ [("jar", jarPath outDir stem, [0x50, 0x4B, 0x03, 0x04]), ("dll", dllPath outDir stem, [0x4D, 0x5A])] $
    \(label, path, magic) -> do
      have <- doesFileExist path
      when have $ do
        bytes <- BS.readFile path
        check ref ("drv-magic " ++ tag ++ "/" ++ label) (take (length magic) (BS.unpack bytes) == magic)
  forM_ [("macho", machoPath outDir stem), ("arm64-elf", armElfPath outDir stem), ("x86_64-elf", x86ElfPath outDir stem)] $
    \(label, path) -> do
      have <- doesFileExist path
      when have $ do
        bytes <- BS.readFile path
        let magic = take 4 (BS.unpack bytes)
        check ref ("drv-magic " ++ tag ++ "/" ++ label) (magic == [0xCF, 0xFA, 0xED, 0xFE] || magic == [0x7F, 0x45, 0x4C, 0x46])
  do
    have <- doesFileExist (x86PePath outDir stem)
    when have $ do
      bytes <- BS.readFile (x86PePath outDir stem)
      check ref ("drv-magic " ++ tag ++ "/x86_64-pe") (take 2 (BS.unpack bytes) == [0x4D, 0x5A])
  -- Zero .jstg.json anywhere under this run's directories.
  allFiles <- mapM (\d -> try (listRec d) :: IO (Either SomeException [FilePath])) [outDir, bdir]
  let jstgs = [p | Right ps <- allFiles, p <- ps, ".jstg.json" `isSuffixOf` p]
  check ref ("drv-no-jstg-json " ++ tag) (null jstgs)
  -- Emitted .bmstg per target: thaw, round-trip, lint.
  forM_ allTargetNames $ \t -> do
    let mtag = tag ++ "/" ++ t
        path = bmstgPath bdir stem t
    have <- doesFileExist path
    check ref ("drv-bmstg-present " ++ mtag) have
    when have $ do
      bytes <- BS.readFile path
      check ref ("drv-bmstg-nonempty " ++ mtag) (BS.length bytes > 8)
      case thawBinary bytes of
        Left thawErr -> check ref ("drv-bmstg-thaw " ++ mtag ++ ": " ++ thawErr) False
        Right mm -> do
          check ref ("drv-bmstg-thaw " ++ mtag) True
          check ref ("drv-bmstg-bytes-exact " ++ mtag) (freezeBinary mm == bytes)
          check ref ("drv-bmstg-lint " ++ mtag) (lintModule mm == Right ())
  return (Just (outDir, bdir))

-- ---------------------------------------------------------------------------
-- Native oracle leg: ghc -O2 --make + run, stdout pinned per fixture.
-- ---------------------------------------------------------------------------

nativeLeg :: IORef Tally -> FilePath -> FilePath -> Fixture -> IO (Maybe String)
nativeLeg ref ghc tmp fx = do
  let tag = fxName fx
      bin = tmp </> tag ++ "-native"
  (cc, _, cerr) <-
    runBounded 300 ((proc ghc ["--make", "-O2", "-o", bin, tmp </> fxMain fx]) {cwd = Just tmp}) ""
  check ref ("nat-compile-" ++ tag) (cc == ExitSuccess)
  unless (cc == ExitSuccess) $ hPutStrLn stderr ("ghc " ++ tag ++ " failed:\n" ++ cerr)
  if cc /= ExitSuccess
    then return Nothing
    else do
      (cr, out, cerr2) <- runBounded 120 (proc bin []) ""
      check ref ("nat-exit-" ++ tag) (cr == ExitSuccess)
      check ref ("nat-stdout-" ++ tag) (out == renderIntOut (fxExpected fx))
      unless (null cerr2) $ hPutStrLn stderr ("stderr " ++ tag ++ ": " ++ cerr2)
      return (Just out)

-- ---------------------------------------------------------------------------
-- Backend differential legs over driver artifacts.
-- ---------------------------------------------------------------------------

-- | Find the @entry@ binder of an emitted module.
findEntry :: MstgModule -> Maybe MstgIdent
findEntry mm =
  case [binderIdent b | item <- mstgItems mm, MstgBind b _ <- bindsOf item, miName (binderIdent b) == "entry"] of
    (e : _) -> Just e
    [] -> Nothing
  where
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- | Load one emitted @.bmstg@ (already checked present by 'driverAll').
-- Total: a missing file or undecodable bytes is 'Nothing' (the caller
-- records a FAIL), never an uncaught exception that aborts the suite.
loadBmstg :: FilePath -> IO (Maybe MstgModule)
loadBmstg path = do
  mBytes <- try (BS.readFile path) :: IO (Either SomeException BS.ByteString)
  case mBytes of
    Left _ -> return Nothing
    Right bytes -> case thawBinary bytes of
      Left _ -> return Nothing
      Right mm -> return (Just mm)

evalLeg :: IORef Tally -> FilePath -> FilePath -> Fixture -> Bool -> String -> IO ()
evalLeg ref _tmp bdir fx useOpt native = do
  let tag = fxName fx ++ (if useOpt then "-opt6" else "-opt0")
      optName = if useOpt then "6pass" else "0pass"
  mMod <- loadBmstg (bmstgPath bdir (fxName fx) "jvm-jar")
  case mMod >>= findEntry of
    Nothing -> check ref ("xb-eval-noentry " ++ tag) False
    Just entry -> case mMod of
      Nothing -> check ref ("xb-eval-noentry " ++ tag) False
      Just mm -> case evalModule mm entry [] of
        Left (EvalError err) -> check ref ("xb-eval-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
        Right val -> do
          check ref ("xb-eval-" ++ optName ++ " " ++ tag) (val == VInt (fxExpected fx))
          check ref ("xb-eval-stdout-parity " ++ tag ++ "/" ++ optName) (renderIntOut (fxExpected fx) == native)

jvmLeg :: IORef Tally -> String -> FilePath -> FilePath -> Fixture -> Bool -> String -> IO ()
jvmLeg ref java outDir _bdir fx useOpt native = do
  let tag = fxName fx ++ (if useOpt then "-opt6" else "-opt0")
      optName = if useOpt then "6pass" else "0pass"
      jar = jarPath outDir (fxName fx)
  have <- doesFileExist jar
  if not have
    then check ref ("xb-jvm-missing " ++ tag) False
    else do
      (code, out, err) <- runBounded 300 (proc java ["-jar", jar]) ""
      check ref ("xb-jvm-exit-" ++ optName ++ " " ++ tag) (code == ExitSuccess)
      unless (code == ExitSuccess) $ hPutStrLn stderr ("java -jar " ++ tag ++ " failed: " ++ out ++ "\n" ++ err)
      check ref ("xb-jvm-stdout-" ++ optName ++ " " ++ tag) (out == native)

cilLeg :: IORef Tally -> FilePath -> FilePath -> Fixture -> Bool -> String -> IO ()
cilLeg ref outDir _bdir fx useOpt native = do
  let tag = fxName fx ++ (if useOpt then "-opt6" else "-opt0")
      optName = if useOpt then "6pass" else "0pass"
      dll = dllPath outDir (fxName fx)
  have <- doesFileExist dll
  if not have
    then check ref ("xb-cil-missing " ++ tag) False
    else do
      bytes <- BS.readFile dll
      case verifyDll bytes of
        Left err -> check ref ("xb-cil-verify-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
        Right summary -> do
          check ref ("xb-cil-verify-" ++ optName ++ " " ++ tag) True
          check ref ("xb-cil-methods-" ++ optName ++ " " ++ tag) (not (null (listMethods summary)))
      case maxStackVerify bytes of
        Left err -> check ref ("xb-cil-maxstack-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
        Right _ -> check ref ("xb-cil-maxstack-" ++ optName ++ " " ++ tag) True
      case Oracle.evalMethod bytes "entry" [] of
        Left err -> check ref ("xb-cil-oracle-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
        Right val -> case val of
          Oracle.VInt n -> do
            check ref ("xb-cil-oracle-" ++ optName ++ " " ++ tag) (n == fxExpected fx)
            check ref ("xb-cil-stdout-parity " ++ tag ++ "/" ++ optName) (renderIntOut n == native)
          _ -> check ref ("xb-cil-oracle-scalar-" ++ optName ++ " " ++ tag ++ ", got " ++ show val) False

armLeg :: IORef Tally -> FilePath -> FilePath -> FilePath -> Fixture -> Bool -> String -> IO ()
armLeg ref tmp outDir _bdir fx useOpt native = do
  let tag = fxName fx ++ (if useOpt then "-opt6" else "-opt0")
      optName = if useOpt then "6pass" else "0pass"
  -- ARM64 ELF: structural verifier coverage on every host.
  do
    let path = armElfPath outDir (fxName fx)
    have <- doesFileExist path
    if not have
      then check ref ("xb-armelf-missing " ++ tag) False
      else do
        bytes <- BS.readFile path
        case verifyElfWithGot ElfPie ElfAarch64 bytes of
          Left err -> check ref ("xb-armelf-verify-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
          Right _ -> check ref ("xb-armelf-verify-" ++ optName ++ " " ++ tag) True
  -- ARM64 Mach-O: verifier plus live execution on aarch64-darwin.
  do
    let path = machoPath outDir (fxName fx)
    have <- doesFileExist path
    if not have
      then check ref ("xb-macho-missing " ++ tag) False
      else do
        bytes <- BS.readFile path
        case verifyMachOWithGot bytes of
          Left err -> check ref ("xb-macho-verify-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
          Right _ -> check ref ("xb-macho-verify-" ++ optName ++ " " ++ tag) True
        let canLive = os == "darwin" && arch == "aarch64"
        if not canLive
          then check ref ("xb-macho-live-skip-" ++ optName ++ " " ++ tag ++ " (host " ++ os ++ "-" ++ arch ++ ")") True
          else do
            let exe = tmp </> fxName fx ++ "-" ++ optName ++ ".macho-run"
            BS.writeFile exe bytes
            perms <- getPermissions exe
            setPermissions exe (perms {executable = True})
            (code, out, errOut) <- runBounded 120 ((proc exe []) {env = Just []}) ""
            check ref ("xb-macho-live-exit-" ++ optName ++ " " ++ tag) (code == ExitSuccess)
            check ref ("xb-macho-live-stdout-" ++ optName ++ " " ++ tag) (out == native)
            check ref ("xb-macho-live-stderr-empty-" ++ optName ++ " " ++ tag) (null errOut)
            check ref ("xb-macho-stdout-parity " ++ tag ++ "/" ++ optName) (out == native)

x86Leg :: IORef Tally -> FilePath -> FilePath -> FilePath -> Fixture -> Bool -> String -> IO ()
x86Leg ref _tmp outDir _bdir fx useOpt native = do
  let tag = fxName fx ++ (if useOpt then "-opt6" else "-opt0")
      optName = if useOpt then "6pass" else "0pass"
      fuel = fxFuel fx
  -- x86_64 PE: structural verifier coverage.
  do
    let path = x86PePath outDir (fxName fx)
    have <- doesFileExist path
    if not have
      then check ref ("xb-x86pe-missing " ++ tag) False
      else do
        bytes <- BS.readFile path
        case verifyPeWithGot PeAmd64 PeExe bytes of
          Left err -> check ref ("xb-x86pe-verify-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
          Right _ -> check ref ("xb-x86pe-verify-" ++ optName ++ " " ++ tag) True
  -- x86_64 ELF: verifier plus simulator at both slides.
  do
    let path = x86ElfPath outDir (fxName fx)
    have <- doesFileExist path
    if not have
      then check ref ("xb-x86elf-missing " ++ tag) False
      else do
        bytes <- BS.readFile path
        case verifyElfWithGot ElfPie ElfX86_64 bytes of
          Left err -> check ref ("xb-x86elf-verify-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
          Right _ -> check ref ("xb-x86elf-verify-" ++ optName ++ " " ++ tag) True
        let want = renderIntOut (fxExpected fx)
            wantBS = map (toEnum . fromEnum) want
        r1 <- timeout (590 * 1000000) (runX86ImageIO bytes simSlideUnslid fuel)
        case r1 of
          Nothing -> check ref ("xb-x86sim-unslid-timeout-" ++ optName ++ " " ++ tag) False
          Just (Left err) -> check ref ("xb-x86sim-unslid-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
          Just (Right res) -> do
            check ref ("xb-x86sim-unslid-exit-" ++ optName ++ " " ++ tag) (srExitCode res == 0)
            check ref ("xb-x86sim-unslid-stdout-" ++ optName ++ " " ++ tag) (BS.unpack (srStdout res) == wantBS)
            check ref ("xb-x86sim-unslid-parity " ++ tag ++ "/" ++ optName) (BS.unpack (srStdout res) == map (toEnum . fromEnum) native)
        r1b <- timeout (590 * 1000000) (runX86ImageIO bytes simSlideUnslid fuel)
        case (r1, r1b) of
          (Just (Right a), Just (Right b)) ->
            check ref ("xb-x86sim-deterministic-" ++ optName ++ " " ++ tag) (srStdout a == srStdout b && srExitCode a == srExitCode b)
          _ -> check ref ("xb-x86sim-deterministic-" ++ optName ++ " " ++ tag) False
        r2 <- timeout (590 * 1000000) (runX86ImageIO bytes simSlideAslr fuel)
        case r2 of
          Nothing -> check ref ("xb-x86sim-slid-timeout-" ++ optName ++ " " ++ tag) False
          Just (Left err) -> check ref ("xb-x86sim-slid-" ++ optName ++ " " ++ tag ++ ": " ++ err) False
          Just (Right res) -> do
            check ref ("xb-x86sim-slid-exit-" ++ optName ++ " " ++ tag) (srExitCode res == 0)
            check ref ("xb-x86sim-slid-stdout-" ++ optName ++ " " ++ tag) (BS.unpack (srStdout res) == wantBS)
        return ()

-- ---------------------------------------------------------------------------
-- Poisoned-PATH leg (INV-COMP-006): tool shims fail, targets still build.
-- ---------------------------------------------------------------------------

poisonLeg :: IORef Tally -> FilePath -> Maybe FilePath -> FilePath -> Fixture -> IO ()
poisonLeg ref driver libdir tmp fx = do
  let shimDir = tmp </> "poison-bin"
      hitLog = tmp </> "poison-hits.log"
      tag = fxName fx ++ "-poison"
      outDir = tmp </> tag ++ "-artifacts"
      bdir = tmp </> tag ++ "-bmstg"
      stem = fxName fx
      srcs = [tmp </> f | (f, _) <- fxFiles fx]
      libArgs = maybe [] (\d -> ["--ghc-libdir", d]) libdir
  createDirectoryIfMissing True shimDir
  forM_ ["clang", "ld", "as", "javac", "jar", "python", "python3"] $ \tool -> do
    let shim = shimDir </> tool
    writeFile shim ("#!/bin/sh\necho \"HIT " ++ tool ++ " $@\" >> \"" ++ hitLog ++ "\"\nexit 1\n")
    perms <- getPermissions shim
    setPermissions shim (perms {executable = True})
  -- Sanity: the shims really fail and really intercept. The sanity
  -- probe itself hits the log, so the log is reset before the driver
  -- run: 'poison-no-hits' must reflect only the driver under test.
  (shimCode, _, _) <- runBounded 30 (proc (shimDir </> "javac") []) ""
  check ref ("poison-shim-fails " ++ tag) (shimCode == ExitFailure 1)
  curEnv <- getEnvironment
  let curPath = maybe "/usr/bin:/bin" id (lookup "PATH" curEnv)
      poisoned = ("PATH", shimDir ++ ":" ++ curPath) : filter ((/= "PATH") . fst) curEnv
  (whichCode, whichOut, _) <- runBounded 30 ((proc "sh" ["-c", "which javac"]) {env = Just poisoned}) ""
  check ref ("poison-intercepts " ++ tag) (whichCode == ExitSuccess && shimDir `isInfixOf` whichOut)
  writeFile hitLog ""
  createDirectoryIfMissing True outDir
  createDirectoryIfMissing True bdir
  let args =
        ["--target=all", "--entry", "entry", "--out-dir", outDir, "--stem", stem, "--emit-bmstg", bdir, "-no-link", "-O1"]
          ++ libArgs
          ++ srcs
  (code, out, err) <- runBounded 600 ((proc driver args) {env = Just poisoned}) ""
  check ref ("poison-drv-exit " ++ tag) (code == ExitSuccess)
  unless (code == ExitSuccess) $
    hPutStrLn stderr ("poison driver " ++ tag ++ " failed: " ++ show code ++ "\n" ++ out ++ "\n" ++ err)
  forM_ [jarPath outDir stem, dllPath outDir stem, machoPath outDir stem, armElfPath outDir stem, x86ElfPath outDir stem, x86PePath outDir stem] $ \path -> do
    have <- doesFileExist path
    check ref ("poison-present " ++ tag ++ " " ++ path) have
  hitContent <- try (readFile hitLog) :: IO (Either SomeException String)
  case hitContent of
    Left _ -> check ref ("poison-no-hits " ++ tag) True
    Right content -> check ref ("poison-no-hits " ++ tag ++ ": " ++ take 200 content) (null content)
  jstgs <- try (listRec outDir) :: IO (Either SomeException [FilePath])
  case jstgs of
    Left ex -> check ref ("poison-list " ++ tag ++ ": " ++ show ex) False
    Right ps -> check ref ("poison-no-jstg-json " ++ tag) (null [p | p <- ps, ".jstg.json" `isSuffixOf` p])

-- ---------------------------------------------------------------------------
-- CLI legs: usage boundaries and -O level agreement (fib only).
-- ---------------------------------------------------------------------------

cliLegs :: IORef Tally -> FilePath -> Maybe FilePath -> FilePath -> Fixture -> IO ()
cliLegs ref driver libdir tmp fx = do
  let srcs = [tmp </> f | (f, _) <- fxFiles fx]
      libArgs = maybe [] (\d -> ["--ghc-libdir", d]) libdir
      tag = fxName fx
  (cBogus, _, _) <-
    runBounded 60 (proc driver (["--target", "bogus-target-xyz", "-no-link"] ++ libArgs ++ srcs)) ""
  check ref "cli-bogus-target" (cBogus /= ExitSuccess)
  (cMissing, _, _) <-
    runBounded 120 (proc driver (["--target=jvm-jar", "-o", tmp </> "missing.jar", "-no-link"] ++ libArgs ++ [tmp </> "NoSuchFile.hs"])) ""
  check ref "cli-missing-input" (cMissing /= ExitSuccess)
  (cNoOut, _, _) <-
    runBounded 120 (proc driver (["--target=jvm-jar", "--entry", "entry", "-no-link"] ++ libArgs ++ srcs)) ""
  check ref "cli-no-outputs" (cNoOut /= ExitSuccess)
  (cBoth, _, _) <-
    runBounded 120 (proc driver (["--target=all", "-o", tmp </> "both.jar", "--entry", "entry", "-no-link"] ++ libArgs ++ srcs)) ""
  check ref "cli-output-conflict" (cBoth /= ExitSuccess)
  (cEntry, _, _) <-
    runBounded 300 (proc driver (["--target=jvm-jar", "-o", tmp </> "nosuchfn.jar", "--entry", "nosuchfn", "-no-link"] ++ libArgs ++ srcs)) ""
  check ref "cli-unknown-entry" (cEntry /= ExitSuccess)
  -- Single-target -o mode produces a runnable-named JAR with PK magic.
  (cSingle, _, _) <-
    runBounded 600 (proc driver (["--target=jvm-jar", "-o", tmp </> "single.jar", "--entry", "entry", "-no-link"] ++ libArgs ++ srcs)) ""
  check ref "cli-single-exit" (cSingle == ExitSuccess)
  singleHave <- doesFileExist (tmp </> "single.jar")
  check ref "cli-single-present" singleHave
  when singleHave $ do
    bytes <- BS.readFile (tmp </> "single.jar")
    check ref "cli-single-magic" (take 4 (BS.unpack bytes) == [0x50, 0x4B, 0x03, 0x04])
  -- -O0/-O1/-O2 driver levels agree through MstgEval on the emitted module.
  results <- forM ["0", "1", "2"] $ \level -> do
    let bdir = tmp </> tag ++ "-O" ++ level ++ "-bmstg"
    createDirectoryIfMissing True bdir
    (code, out, err) <-
      runBounded
        600
        ( proc driver (["--target=cil-dll", "-o", tmp </> tag ++ "-O" ++ level ++ ".dll", "--entry", "entry", "--stem", tag, "--emit-bmstg", bdir, "-no-link", "-O" ++ level] ++ libArgs ++ srcs)
        )
        ""
    check ref ("cli-O" ++ level ++ "-exit") (code == ExitSuccess)
    unless (code == ExitSuccess) $
      hPutStrLn stderr ("cli -O" ++ level ++ " failed:\n" ++ out ++ "\n" ++ err)
    mMod <- loadBmstg (bmstgPath bdir tag "cil-dll")
    case mMod >>= findEntry of
      Nothing -> check ref ("cli-O" ++ level ++ "-noentry") False >> return Nothing
      Just entry -> case mMod of
        Nothing -> check ref ("cli-O" ++ level ++ "-noentry") False >> return Nothing
        Just mm -> case evalModule mm entry [] of
          Left (EvalError msg) -> check ref ("cli-O" ++ level ++ "-eval: " ++ msg) False >> return Nothing
          Right val -> do
            check ref ("cli-O" ++ level ++ "-eval") (val == VInt (fxExpected fx))
            return (Just val)
  case results of
    [Just a, Just b, Just c] -> do
      check ref "cli-O-agree-01" (a == b)
      check ref "cli-O-agree-12" (b == c)
    _ -> check ref "cli-O-agree (skipped: a level failed above)" False

-- ---------------------------------------------------------------------------
-- Negative / fail-closed gates.
-- ---------------------------------------------------------------------------

negUnbound, negCharge, negDepth :: MstgModule
negUnbound = kcMod "NegUnbound" [closure0 (gIdent "main") (MVar (lIdent "ghost" 99))]
negCharge = kcMod "NegCharge" [closure0 (gIdent "main") (MChargeBytes (-3) (MLit (NumberLit "int" "0")))]
negDepth =
  kcMod "NegDepth" [closure0 (gIdent "main") (MPureRecCall (gIdent "main") [] (maxPureRecDepth + 2) [MstgRep "int"])]

kcMod :: String -> [MstgBind] -> MstgModule
kcMod name binds = MstgModule "test" name "jvm25" "2.2-draft" [] [] [] [] [] [MBindGroup False binds]

gIdent :: String -> MstgIdent
gIdent name = MstgIdent (Just "test") (Just "Bridge") "v" name Nothing Nothing

lIdent :: String -> Integer -> MstgIdent
lIdent = localIdent

closure0 :: MstgIdent -> MstgExpr -> MstgBind
closure0 ident body =
  MstgBind (MstgBinder ident [MstgRep "lifted"] (Just False)) (MClosure "reentrant" "current" [] [] body (Just [MstgRep "lifted"]) Nothing)

hasMessage :: String -> [LintError] -> Bool
hasMessage sub = any (\err -> sub `isInfixOf` lintMessage err || sub `isInfixOf` lintScope err)

negativeLeg :: IORef Tally -> FilePath -> IO ()
negativeLeg ref tmp = do
  check ref "neg-lint-unbound-nonempty" (not (null (lintErrors negUnbound)))
  check ref "neg-lint-unbound" (hasMessage "unbound variable" (lintErrors negUnbound))
  check ref "neg-lint-charge-nonempty" (not (null (lintErrors negCharge)))
  check ref "neg-lint-charge" (hasMessage "non-negative" (lintErrors negCharge))
  check ref "neg-lint-depth-nonempty" (not (null (lintErrors negDepth)))
  check ref "neg-lint-depth" (hasMessage "maxDepth" (lintErrors negDepth))
  -- Truncated codec input fails closed (uses the fib 0-pass JVM module).
  let bpath = tmp </> "fib20-opt0-bmstg" </> "fib20.jvm-jar.bmstg"
  have <- doesFileExist bpath
  if not have
    then do
      check ref "neg-truncated-skip (no fib20 opt0 bmstg; run without --only)" True
      check ref "neg-empty-skip (no fib20 opt0 bmstg; run without --only)" True
    else do
      full <- BS.readFile bpath
      check ref "neg-truncated" (isLeft (thawBinary (BS.take 10 full)))
      check ref "neg-empty" (isLeft (thawBinary BS.empty))

-- ---------------------------------------------------------------------------
-- StgToMstgCheck re-run (zero regressions on the untouched producer suite).
-- ---------------------------------------------------------------------------

stgRerun :: IORef Tally -> [String] -> FilePath -> IO ()
stgRerun ref args ghc = case (flagValue "--stg-check" args, flagValue "--stg-driver" args) of
  (Just stgCheck, Just stgDriver) -> do
    (code, out, err) <-
      runBounded 1500 (proc stgCheck ["--driver", stgDriver, "--ghc", ghc]) ""
    check ref "stg-rerun-exit" (code == ExitSuccess)
    unless (code == ExitSuccess) $ hPutStrLn stderr ("stg-check failed:\n" ++ out ++ "\n" ++ err)
    check ref "stg-rerun-zero-failures" ("0 failed" `isInfixOf` out)
  _ -> do
    check ref "stg-rerun-skip (pass --stg-check and --stg-driver to enable)" True
    check ref "stg-rerun-count-skip (pass --stg-check and --stg-driver to enable)" True

-- ---------------------------------------------------------------------------
-- Main.
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  driver <- case flagValue "--driver" args of
    Just d -> return d
    Nothing -> hPutStrLn stderr "usage: StgMultiTargetCheck --driver PATH [--ghc PATH] [--java PATH] [--stg-check PATH --stg-driver PATH] [--only NAME] [--keep-tmp]" >> exitFailure
  let ghc = case flagValue "--ghc" args of
        Just p -> p
        Nothing -> "ghc"
      java = case flagValue "--java" args of
        Just p -> p
        Nothing -> "java"
      keepTmp = hasFlag "--keep-tmp" args
  sysTmp <- getTemporaryDirectory
  -- 'createTempDirectory' is absent from the pinned boot 'directory'
  -- package, so claim a fresh per-run directory with a numeric suffix
  -- instead (single check process per workdir).
  tmp <- claimWorkdir sysTmp "stg-multi-target-check"
  putStrLn ("workdir: " ++ tmp)
  putStrLn ("driver: " ++ driver ++ " ghc: " ++ ghc ++ " java: " ++ java)
  (lc, libOut, _) <- runBounded 60 (proc ghc ["--print-libdir"]) ""
  let libdir = case (lc, lines libOut) of
        (ExitSuccess, d : _) -> Just d
        _ -> Nothing
  putStrLn ("ghc-libdir: " ++ maybe "<none>" id libdir)
  ref <- newTally
  let selected = case flagValue "--only" args of
        Nothing -> fixtures
        Just n -> filter ((== n) . fxName) fixtures
  when (null selected) $ do
    check ref "fixtures-nonempty" False
    hPutStrLn stderr ("unknown --only fixture (want one of: " ++ unwords (map fxName fixtures) ++ ")")
  forM_ selected $ \fx -> do
    writeFixture tmp fx
    mNative <- nativeLeg ref ghc tmp fx
    mAll0 <- driverAll ref driver libdir tmp fx False
    case (mNative, mAll0) of
      (Just native, Just (outDir, bdir)) -> do
        evalLeg ref tmp bdir fx False native
        jvmLeg ref java outDir bdir fx False native
        cilLeg ref outDir bdir fx False native
        armLeg ref tmp outDir bdir fx False native
        x86Leg ref tmp outDir bdir fx False native
      _ -> check ref ("suite-aborted-opt0 " ++ fxName fx) False
    mAll6 <- driverAll ref driver libdir tmp fx True
    case (mNative, mAll6) of
      (Just native, Just (outDir, bdir)) -> do
        evalLeg ref tmp bdir fx True native
        jvmLeg ref java outDir bdir fx True native
        cilLeg ref outDir bdir fx True native
        armLeg ref tmp outDir bdir fx True native
        x86Leg ref tmp outDir bdir fx True native
      _ -> check ref ("suite-aborted-opt6 " ++ fxName fx) False
  case selected of
    [] -> check ref "poison-skip (no fixtures selected)" True
    (fibFx : _) -> do
      writeFixture tmp fibFx
      poisonLeg ref driver libdir tmp fibFx
  case selected of
    [] -> check ref "cli-skip (no fixtures selected)" True
    (fibFx : _) -> do
      writeFixture tmp fibFx
      cliLegs ref driver libdir tmp fibFx
  negativeLeg ref tmp
  stgRerun ref args ghc
  Tally p f <- readIORef ref
  putStrLn (show p ++ " passed, " ++ show f ++ " failed")
  putStrLn ("workdir: " ++ tmp)
  unless (keepTmp || f > 0) (removeDirectoryRecursive tmp `catch` ignoreIO)
  if f > 0 then exitFailure else exitSuccess
  where
    ignoreIO :: SomeException -> IO ()
    ignoreIO _ = return ()
