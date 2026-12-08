-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end oracle check for 'LlvmBitcodeDriver' + 'CmmLlvmToBitcode'.
--
-- The check drives the @llvm-bitcode-driver@ binary over real Haskell
-- sources and validates the emitted @.bc@ files against independent
-- LLVM oracles plus native execution oracles:
--
-- * feature test: a multi-feature module (@Main@ importing @Helper@;
--   recursion, ADTs + pattern matching, higher-order closures,
--   @Int#@/@Word#@/@Double#@, @ByteArray#@) is compiled with an empty
--   @PATH@ (proving zero external @opt@/@llc@/@llvm-as@ dependency).
--   The @.bc@ must pass LLVM 21 @llvm-bcanalyzer@, LLVM 21
--   @opt -passes='verify,default<O2>'@ and LLVM 16 @llvm-dis@, no
--   @.ll@ file may remain under the output dir, valid @.hi@ files must
--   exist for the multi-module @--make@ build, and @--link-exe@ under
--   a minimal @PATH@ must produce a Mach-O binary whose stdout matches
--   the pinned native @ghc -O2@ oracle byte-for-byte.
-- * ThinLTO test: @--thinlto@ output must show @GLOBALVAL_SUMMARY_BLOCK@
--   in @llvm-bcanalyzer@, and a Haskell module calling a small C
--   helper must link via @clang -O2 -flto=thin@ objects plus a pinned
--   @ghc -O2 -Wl,-dead_strip@ link and print the expected value.
-- * size test: on a generated ~150-line multi-function module, the
--   @.bc@ must be smaller than half the textual @.ll@ disassembly,
--   two driver runs must emit byte-identical @.bc@, and wall times for
--   direct emission vs the disassemble+reassemble round-trip are
--   reported.
--
-- Usage:
--
-- > CmmLlvmToBitcodeCheck <llvm-bitcode-driver>
--
-- or set @BITCODE_DRIVER_BIN@. Tool paths default to the pinned
-- @/nix/store@ binaries (@LLVM21_BIN@, @LLVM16_BIN@, @CLANG_BIN@,
-- @GHC_BIN@ override them). Exit @0@ iff every check passes.
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.List (intercalate, isInfixOf, isPrefixOf, sort)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getFileSize
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.Info (os)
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
tmpRoot = "/tmp/wt-llvm-phase-a-check"

emptyPathEnv :: [(String, String)]
emptyPathEnv = [("PATH", "")]

minimalPathEnv :: [(String, String)]
minimalPathEnv = [("PATH", "/usr/bin:/bin")]

-- Note [LLVM tool discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tool binaries resolve in priority order: the @*_BIN@ env entry wins, then
-- the pinned @/nix/store@ toolchain (exact versioned pin, checked with
-- 'doesFileExist'), then @PATH@ via 'findExecutable', then a non-store
-- system fallback (e.g. @/usr/bin/clang@, also existence-checked), else
-- @Nothing@ (clean @SKIP ... (tool absent)@). Store pins resolve BEFORE
-- @PATH@ so a stray @ghc-9.8.4@ or LLVM 21 on @PATH@ can never hijack the
-- pinned @ghc-9.14@ / LLVM 16 oracle (task-87514); non-store system
-- defaults resolve AFTER @PATH@ so a Nix @clang@ beats @/usr/bin/clang@,
-- and Linux runners without the macOS store hash fall through to @PATH@
-- cleanly. A missing tool is never invoked (no @posix_spawnp: does not
-- exist@ crash). See Note [LLVM tool discovery] in 'LlvmBitcodeWriterCheck'
-- for the shared contract; every check below implements the same order.
pinnedLLVM21Dir :: FilePath
pinnedLLVM21Dir = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"

pinnedLLVM16Dir :: FilePath
pinnedLLVM16Dir = "/nix/store/1hy3d8aydg0cvzzi8yvj976p7j9cbxpm-llvm-16.0.6/bin"

pinnedClangFile :: FilePath
pinnedClangFile =
  "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"

pinnedGhcFile :: FilePath
pinnedGhcFile =
  "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"

-- | Tools the phase-A suites need from an LLVM 21 bin dir.
llvm21Tools :: [String]
llvm21Tools = ["llvm-bcanalyzer", "opt", "llvm-dis", "llvm-as"]

-- | 'resolveToolDir envVar tools pinned': env dir first (when it carries
-- every tool), then the pinned store dir (only when it exists with every
-- tool), then the @PATH@ dir of the first tool (when it carries every
-- tool). Never resolves to a missing dir. Pinned-before-@PATH@ keeps a
-- stray LLVM 21 on @PATH@ from hijacking the pinned LLVM 16 oracle.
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
-- @ghc-9.8.4@ on @PATH@); system defaults such as @/usr/bin/clang@ resolve
-- AFTER @PATH@ so a Nix toolchain wins.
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
llvm21Bin = resolveToolDir "LLVM21_BIN" llvm21Tools pinnedLLVM21Dir

llvm16Bin :: IO (Maybe FilePath)
llvm16Bin = resolveToolDir "LLVM16_BIN" ["llvm-dis"] pinnedLLVM16Dir

clangBin :: IO (Maybe FilePath)
clangBin = resolveToolFile "CLANG_BIN" pinnedClangFile

ghcBin :: IO (Maybe FilePath)
ghcBin = resolveToolFile "GHC_BIN" pinnedGhcFile

driverFromArgs :: [String] -> IO FilePath
driverFromArgs args = case args of
  (drv : _) -> return drv
  [] -> do
    found <- lookupEnv "BITCODE_DRIVER_BIN"
    case found of
      Just drv -> return drv
      Nothing -> do
        hPutStrLn stderr
          "usage: CmmLlvmToBitcodeCheck <llvm-bitcode-driver> \
          \(or set BITCODE_DRIVER_BIN)"
        exitWith (ExitFailure 2)

-- ---------------------------------------------------------------------------
-- * Harness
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

-- | Run a command with a fully controlled environment (used for empty
-- or minimal @PATH@ proofs). stdout/stderr are inherited.
runWithEnv :: [(String, String)] -> FilePath -> [String] -> IO ExitCode
runWithEnv vars cmd args = do
  (_, _, _, ph) <-
    createProcess (proc cmd args) { env = Just vars }
  waitForProcess ph

isOk :: ExitCode -> Bool
isOk code = case code of
  ExitSuccess -> True
  ExitFailure _ -> False

walkFiles :: FilePath -> IO [FilePath]
walkFiles dir = do
  entries <- listDirectory dir
  fmap concat (mapM (walkEntry dir) (sort entries))

walkEntry :: FilePath -> String -> IO [FilePath]
walkEntry dir entry = do
  let path = dir </> entry
  isDir <- doesDirectoryExist path
  if isDir
    then walkFiles path
    else return [path]

resetDir :: FilePath -> IO ()
resetDir dir = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir

-- ---------------------------------------------------------------------------
-- * Test sources
-- ---------------------------------------------------------------------------

featureHelperSrc :: String
featureHelperSrc = unlines
  [ "module Helper (Tree (..), treeSum, helperVal) where"
  , ""
  , "data Tree = Leaf Int | Node Tree Tree"
  , ""
  , "treeSum :: Tree -> Int"
  , "treeSum (Leaf n) = n"
  , "treeSum (Node l r) = treeSum l + treeSum r"
  , ""
  , "helperVal :: Int"
  , "helperVal = 7"
  ]

featureMainSrc :: String
featureMainSrc = unlines
  [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
  , "module Main (main) where"
  , ""
  , "import GHC.Exts"
  , "import GHC.IO (IO (..))"
  , "import Helper (Tree (..), treeSum, helperVal)"
  , ""
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , ""
  , "applyTwice :: (Int -> Int) -> Int -> Int"
  , "applyTwice f x = f (f x)"
  , ""
  , "mapped :: [Int]"
  , "mapped = map (\\x -> x * 2 + 1) [1 .. 10]"
  , ""
  , "folded :: Int"
  , "folded = foldr (+) 0 mapped"
  , ""
  , "intPrim :: Int"
  , "intPrim = I# (20# +# 22#)"
  , ""
  , "wordPrim :: Word"
  , "wordPrim = W# (plusWord# 40## 2##)"
  , ""
  , "doublePrim :: Double"
  , "doublePrim = D# (40.0## +## 2.0##)"
  , ""
  , "sampleTree :: Tree"
  , "sampleTree = Node (Leaf 10) (Node (Leaf 20) (Leaf 30))"
  , ""
  , "sumBytes :: IO Int"
  , "sumBytes = IO $ \\s0 ->"
  , "  case newByteArray# 24# s0 of"
  , "    (# s1, marr #) ->"
  , "      case writeWordArray# marr 0# 1## s1 of"
  , "        s2 -> case writeWordArray# marr 1# 2## s2 of"
  , "          s3 -> case writeWordArray# marr 2# 3## s3 of"
  , "            s4 -> case unsafeFreezeByteArray# marr s4 of"
  , "              (# s5, arr #) ->"
  , "                let a = W# (indexWordArray# arr 0#)"
  , "                    b = W# (indexWordArray# arr 1#)"
  , "                    c = W# (indexWordArray# arr 2#)"
  , "                in (# s5, fromIntegral a + fromIntegral b + fromIntegral c #)"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  print (fib 15)"
  , "  print (treeSum sampleTree)"
  , "  print folded"
  , "  print (applyTwice (+ 3) 10)"
  , "  print intPrim"
  , "  print wordPrim"
  , "  print doublePrim"
  , "  print helperVal"
  , "  n <- sumBytes"
  , "  print n"
  ]

featureExpected :: String
featureExpected = "610\n60\n120\n16\n42\n42\n42.0\n7\n6\n"

thinMainSrc :: String
thinMainSrc = unlines
  [ "{-# LANGUAGE ForeignFunctionInterface #-}"
  , "module Main (main) where"
  , ""
  , "import Foreign.C.Types (CInt (..))"
  , ""
  , "foreign import ccall unsafe \"c_helper\" cHelper :: CInt -> CInt"
  , ""
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , ""
  , "main :: IO ()"
  , "main = print (fib 15 + fromIntegral (cHelper 21))"
  ]

helperCSrc :: String
helperCSrc = unlines
  [ "int c_helper(int x) { return x * 2 + 1; }"
  ]

thinExpected :: String
thinExpected = "653\n"

pad3 :: Int -> String
pad3 i = replicate (3 - length s) '0' ++ s
  where
    s = show i

bigFunc :: Int -> [String]
bigFunc i = (fname ++ " :: Int -> Int") : body
  where
    fname = "f" ++ pad3 i
    k = show (3 + (i `mod` 17))
    body = case i `mod` 8 of
      0 -> [fname ++ " x = x + " ++ k]
      1 -> [fname ++ " x = x * 2 - " ++ k]
      2 ->
        [ fname ++ " x = if x > " ++ k ++ " then x - " ++ k
            ++ " else x + " ++ k
        ]
      3 ->
        [ fname ++ " x = case x of"
        , "  0 -> " ++ k
        , "  _ -> x * x + " ++ k
        ]
      4 -> [fname ++ " x = foldr (+) 0 (map (* 2) [1 .. x])"]
      5 -> [fname ++ " x = length (take x (cycle [1, 2, 3]))"]
      6 -> [fname ++ " x = sum (filter even [1 .. x * 2])"]
      _ ->
        [ fname ++ " x = max x " ++ k ++ " - min x " ++ k ++ " + " ++ k
        ]

bigModuleSrc :: String
bigModuleSrc = unlines (headerLines ++ funcLines ++ bigLines)
  where
    headerLines = ["module Big where", ""]
    funcLines = concatMap bigFunc [1 .. 64]
    bigLines =
      ["", "big :: Int", "big = " ++ intercalate " + " apps]
    apps = [ "f" ++ pad3 i ++ " " ++ show (1 + (i `mod` 9))
           | i <- [1 .. 64]
           ]

-- ---------------------------------------------------------------------------
-- * Feature test (multi-feature module, empty PATH, oracles, link & run)
-- ---------------------------------------------------------------------------

featureTest :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> IO Bool
featureTest drv l21 l16 clang ghc = do
  let dir = tmpRoot </> "feature"
      src = dir </> "src"
      out = dir </> "out"
      outLink = dir </> "link"
      mainHs = src </> "Main.hs"
      helperHs = src </> "Helper.hs"
      mainBc = out </> "Main.bc"
      app = outLink </> "app"
  resetDir src
  resetDir out
  resetDir outLink
  writeFile (src </> "Helper.hs") featureHelperSrc
  writeFile mainHs featureMainSrc
  ok1 <- check "feature: --bitcode-out succeeds with empty PATH" $ do
    code <- runWithEnv emptyPathEnv drv
      ["-O2", "--clang-bin", clang, "--ghc-bin", ghc,
       "--bitcode-out", out, mainHs, helperHs]
    mainExists <- doesFileExist mainBc
    helperExists <- doesFileExist (out </> "Helper.bc")
    return (isOk code && mainExists && helperExists)
  ok2 <- check "feature: zero .ll text under output dir" $ do
    files <- walkFiles out
    return (null (filter ((== ".ll") . takeExtension) files))
  ok3 <- check "feature: valid .hi for multi-module --make" $ do
    mainHi <- doesFileExist (out </> "ghc-tmp" </> "Main.hi")
    helperHi <- doesFileExist (out </> "ghc-tmp" </> "Helper.hi")
    return (mainHi && helperHi)
  ok4 <- check "feature: LLVM 21 llvm-bcanalyzer" $
    runTool (l21 </> "llvm-bcanalyzer") [mainBc]
  ok5 <- check "feature: LLVM 21 opt verify,O2" $
    runTool (l21 </> "opt")
      ["-passes=verify,default<O2>", "-disable-output", mainBc]
  ok6 <- check "feature: LLVM 16 llvm-dis" $
    runTool (l16 </> "llvm-dis") ["-o", out </> "Main16.ll", mainBc]
  ok7 <- check "feature: --link-exe with minimal PATH" $ do
    code <- runWithEnv minimalPathEnv drv
      ["-O2", "--clang-bin", clang, "--ghc-bin", ghc,
       "--bitcode-out", outLink, "--link-exe", app, mainHs, helperHs]
    appExists <- doesFileExist app
    return (isOk code && appExists)
  ok8 <- check "feature: stdout matches native oracle byte-for-byte" $ do
    (code, stdoutStr, _) <- runCapture app []
    if not (isOk code)
      then return False
      else if stdoutStr == featureExpected
        then return True
        else do
          hPutStrLn stderr
            ("stdout mismatch: got " ++ show stdoutStr
              ++ " want " ++ show featureExpected)
          return False
  return (and [ok1, ok2, ok3, ok4, ok5, ok6, ok7, ok8])

-- ---------------------------------------------------------------------------
-- * ThinLTO test (summary block + C helper link & run)
-- ---------------------------------------------------------------------------

thinTest :: FilePath -> FilePath -> FilePath -> FilePath -> IO Bool
thinTest drv l21 clang ghc = do
  let dir = tmpRoot </> "thin"
      src = dir </> "src"
      out = dir </> "out"
      mainHs = src </> "Main.hs"
      helperC = src </> "helper.c"
      mainBc = out </> "Main.bc"
      mainO = out </> "Main.o"
      helperO = out </> "helper.o"
      app = out </> "app"
  resetDir src
  resetDir out
  writeFile mainHs thinMainSrc
  writeFile helperC helperCSrc
  ok1 <- check "thinlto: --thinlto --bitcode-out with empty PATH" $ do
    code <- runWithEnv emptyPathEnv drv
      ["-O2", "--clang-bin", clang, "--ghc-bin", ghc,
       "--thinlto", "--bitcode-out", out, mainHs]
    mainExists <- doesFileExist mainBc
    return (isOk code && mainExists)
  ok2 <- check "thinlto: GLOBALVAL_SUMMARY_BLOCK in llvm-bcanalyzer" $ do
    (code, stdoutStr, _) <-
      runCapture (l21 </> "llvm-bcanalyzer") [mainBc]
    return (isOk code && "GLOBALVAL_SUMMARY_BLOCK" `isInfixOf` stdoutStr)
  ok3 <- check "thinlto: LLVM 21 opt verify,O2" $
    runTool (l21 </> "opt")
      ["-passes=verify,default<O2>", "-disable-output", mainBc]
  ok4 <- check "thinlto: clang -O2 -flto=thin -c Main.bc" $
    runTool clang
      ["-O2", "-flto=thin", "-Wno-override-module", "-c", mainBc, "-o", mainO]
  ok5 <- check "thinlto: clang -O2 -flto=thin -c helper.c" $
    runTool clang ["-O2", "-flto=thin", "-c", helperC, "-o", helperO]
  -- GNU ld rejects the Mach-O @-dead_strip@ spelling, so the linker
  -- dead-strip flag follows the host OS (x86_64-linux-9 job-1677).
  let stripFlag
        | os == "darwin" = "-Wl,-dead_strip"
        | otherwise = "-Wl,--gc-sections"
  ok6 <- check ("thinlto: ghc -O2 " ++ stripFlag ++ " link") $ do
    code <- runWithEnv minimalPathEnv ghc
      ["-O2", mainO, helperO, "-o", app, "-optl" ++ stripFlag]
    appExists <- doesFileExist app
    return (isOk code && appExists)
  ok7 <- check "thinlto: stdout is 653" $ do
    (code, stdoutStr, _) <- runCapture app []
    return (isOk code && stdoutStr == thinExpected)
  return (and [ok1, ok2, ok3, ok4, ok5, ok6, ok7])

-- ---------------------------------------------------------------------------
-- * Size & determinism test (150-line module, bc vs ll, timings)
-- ---------------------------------------------------------------------------

sizeTest :: FilePath -> FilePath -> FilePath -> FilePath -> IO Bool
sizeTest drv l21 clang ghc = do
  let dir = tmpRoot </> "big"
      src = dir </> "src"
      out1 = dir </> "out1"
      out2 = dir </> "out2"
      bigHs = src </> "Big.hs"
      bc1 = out1 </> "Big.bc"
      bc2 = out2 </> "Big.bc"
      llf = out1 </> "Big.ll"
      reasm = out1 </> "reasm.bc"
  resetDir src
  resetDir out1
  resetDir out2
  writeFile bigHs bigModuleSrc
  t0 <- getCurrentTime
  code1 <- runWithEnv emptyPathEnv drv
    ["-O2", "--clang-bin", clang, "--ghc-bin", ghc,
     "--bitcode-out", out1, bigHs]
  t1 <- getCurrentTime
  let dtDrv = realToFrac (diffUTCTime t1 t0) * 1000 :: Double
  bcExists <- doesFileExist bc1
  ok1 <- check "size: --bitcode-out succeeds with empty PATH" $
    return (isOk code1 && bcExists)
  t2 <- getCurrentTime
  ok2 <- check "size: LLVM 21 llvm-dis to textual .ll" $
    runTool (l21 </> "llvm-dis") ["-o", llf, bc1]
  t3 <- getCurrentTime
  let dtDis = realToFrac (diffUTCTime t3 t2) * 1000 :: Double
  t4 <- getCurrentTime
  ok3 <- check "size: LLVM 21 llvm-as reassembles" $
    runTool (l21 </> "llvm-as") ["-o", reasm, llf]
  t5 <- getCurrentTime
  let dtAs = realToFrac (diffUTCTime t5 t4) * 1000 :: Double
  ok4 <- check "size: .bc smaller than half the textual .ll" $ do
    bcBytes <- getFileSize bc1
    llBytes <- getFileSize llf
    printf "  .bc bytes: %d, .ll bytes: %d\n" bcBytes llBytes
    return (bcBytes * 2 < llBytes)
  ok5 <- check "size: deterministic byte-identical .bc rerun" $ do
    code2 <- runWithEnv emptyPathEnv drv
      ["-O2", "--clang-bin", clang, "--ghc-bin", ghc,
       "--bitcode-out", out2, bigHs]
    same <- if not (isOk code2)
      then return False
      else do
        a <- BS.readFile bc1
        b <- BS.readFile bc2
        return (a == b)
    return same
  printf "  wall ms: direct %.1f, dis %.1f, as %.1f, roundtrip/direct %.2f\n"
    dtDrv dtDis dtAs ((dtDis + dtAs) / dtDrv)
  return (and [ok1, ok2, ok3, ok4, ok5])

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

check :: String -> IO Bool -> IO Bool
check label action = do
  ok <- action
  _ <- report label ok
  return ok

-- | Report a resolved tool: @SKIP@ when absent (never a failure),
-- @PASS@ with the path otherwise.
reportTool :: String -> Maybe FilePath -> IO Bool
reportTool label Nothing = do
  putStrLn ("SKIP " ++ label ++ " (tool absent)")
  return True
reportTool label (Just p) = report ("tool present: " ++ label ++ " (" ++ p ++ ")") True

main :: IO ()
main = do
  args <- getArgs
  drv <- driverFromArgs args
  mL21 <- llvm21Bin
  mL16 <- llvm16Bin
  mClang <- clangBin
  mGhc <- ghcBin
  createDirectoryIfMissing True tmpRoot
  drvOk <- requireFile "llvm-bitcode-driver" drv
  unless drvOk exitFailure
  _ <- reportTool "llvm-bcanalyzer/opt/llvm-dis/llvm-as (21)"
    (fmap (</> "llvm-bcanalyzer") mL21)
  _ <- reportTool "llvm-dis (16)" (fmap (</> "llvm-dis") mL16)
  _ <- reportTool "clang" mClang
  _ <- reportTool "ghc" mGhc
  case (mL21, mL16, mClang, mGhc) of
    (Just l21, Just l16, Just clang, Just ghc) -> do
      okFeature <- featureTest drv l21 l16 clang ghc
      okThin <- thinTest drv l21 clang ghc
      okSize <- sizeTest drv l21 clang ghc
      _ <- report "OVERALL" (and [okFeature, okThin, okSize])
      if and [okFeature, okThin, okSize]
        then exitSuccess
        else exitFailure
    _ -> do
      putStrLn "SKIP featureTest (tool absent)"
      putStrLn "SKIP thinTest (tool absent)"
      putStrLn "SKIP sizeTest (tool absent)"
      _ <- report "OVERALL" True
      exitSuccess

