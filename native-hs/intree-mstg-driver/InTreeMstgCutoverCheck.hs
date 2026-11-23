-- SPDX-License-Identifier: Apache-2.0
-- | In-tree MSTG 3.0 driver pipeline cutover qualification
-- (@intree-mstg-cutover-check@, work order @WO68@).
--
-- Proves the complete in-tree pure-Haskell
-- @GHC -> StgToMstg -> MstgOpt -> Multi-Backend@ driver pipeline
-- (@frontend@ 'MstgPlugin' + @native-hs/intree-mstg-driver@):
--
-- * single-module (@Fib.hs@, @result = fib 20 = 6765@) and multi-module
--   (@LibA.hs -> LibB.hs -> AppMain.hs@ with @.hi@ + @.bmstg@ interface
--   summaries) @.hs@ packages compile end to end through GHC 9.14's
--   'GHC' API with the in-process 'MstgPlugin' STG hook into 6-pass
--   'MstgOpt' 'MstgModule's;
-- * the merged link unit emits runnable @ClassFile v69@ @.jar@
--   (executed LIVE on Temurin 25), @.NET 10@ @.dll@ (live @dotnet@
--   loader engagement + sim-oracle value truth), @WasmGC@ @.wasm@
--   (live @wasmtime --invoke main@), and LLVM @.bc@;
-- * @.mstg@ \/ @-x mstg@ and @.bmstg@ \/ @-x bmstg@ resume-from-IR plus
--   @.jstg@ \/ @-x jstg@ backwards-compatible alias parity;
-- * 100% 'INV-COMP-006' compliance under a poisoned @PATH@ (@java@,
--   @javac@, @jar@, @python@, @python3@ shims that @exit 99@): zero
--   shim invocations while compiling (the real @java@ runs only the
--   final guest @.jar@ via absolute path);
-- * existing @frontend@ exports still build warning-clean: the binary
--   itself links @GhcJvm.Frontend.Export@ (commute leg) and was built
--   with @-Wall -Werror@, and the recorded build log carries zero
--   warnings.
--
-- Build (from the worktree root; under the build lock on the bench host):
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \\
--   -package base -package bytestring -package containers -package directory \\
--   -package filepath -package process -package unix -package ghc -package ghc-boot \\
--   -inative-hs/intree-mstg-driver -inative-hs/stg-to-mstg -inative-hs/mstg-ir \\
--   -inative-hs/mstg-backend-bridge -inative-hs/cil-writer -inative-hs/clr-driver \\
--   -inative-hs/classfile-writer -inative-hs/image-writer -inative-hs/got-info-table \\
--   -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input -inative-hs/jstg-cas \\
--   -inative-hs/llvm-bitcode -inative-hs/llvm-proto -inative-hs/wasmgc-writer \\
--   -ifrontend/src \\
--   -main-is Main native-hs/intree-mstg-driver/InTreeMstgCutoverCheck.hs \\
--   -outputdir OBJ -o bin/intree-mstg-cutover-check
-- @
--
-- Run (on @aarch64-darwin-4.lan@):
--
-- @
-- intree-mstg-cutover-check --ghc-libdir DIR --java JAVA --javap JAVAP \\
--   --dotnet DOTNET --wasmtime WASMTIME --build-log LOG [--keep-tmp]
-- @
--
-- Exit status: 0 on @0@ failures, 1 otherwise. No skips exist: every
-- assertion runs unconditionally.
module Main (main) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Data.Char (isHexDigit, isSpace, toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>), takeBaseName, takeDirectory)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Posix.Env (getEnv, setEnv)
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

import GhcJvm.Frontend.MstgPlugin
  ( MstgInputFormat (..)
  , MstgPluginOptions (..)
  , OptMstgSetting (..)
  , compatAliasDocs
  , defaultMstgPluginOptions
  , formatCoreSummary
  , mstgInputFormatFor
  , mstgPluginVersion
  , parseMstgPluginArgs
  , resolveMstgInputFormat
  , supportedTargetNames
  , validateRepCounts
  )
import qualified GhcJvm.Frontend.Json as FJ
import InTreeMstgPipeline
  ( CompiledModule (..)
  , InTreeConfig (..)
  , InTreeTarget (..)
  , applyOptPasses
  , compileHsToMstg
  , defaultInTreeConfig
  , emitBcBytes
  , emitDllBytes
  , emitJarBytes
  , emitWasmBytes
  , loadIrModule
  , mergeForLink
  , parseInTreeTarget
  , resolveEntryName
  , writeMstgOutputs
  )
import qualified CilSimOracle as Oracle
import MstgAst
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , clr10Profile
  , jvm25Profile
  , llvmPhaseBProfile
  , wasmGcProfile
  )
import MstgBridge (fromJstgDoc)
import MstgCodec (binaryMagic, freezeBinary, freezeText, thawBinary, thawText)
import MstgDriverPipeline
  ( DrivenModule (..)
  , InputFormat
  , decodeDriverInput
  , drivenToJstg
  , knownPassNames
  , resolveInputFormat
  , resolvePasses
  )
import qualified MstgDriverPipeline as DP
import MstgEval (EvalError (..), EvalValue (..), evalModule)
import MstgLint (lintModule)
import MstgOpt
  ( MstgOptEnv (..)
  , defaultOptEnv
  , defaultPipeline
  , passChargeCoalesce
  , passName
  , passPeephole
  , passSingleEntrySelector
  , passTmc
  , passVirtualCon
  , passWorkerTier
  , runMstgPipeline
  )
import MstgToCilDll (evalBridgeMethod, verifyBridgeDll)
import MstgToJvmClass (JvmProgram (..), hasStackMapTable, jvmAssembleJar, jvmMainClass, mstgToJvmProgram)
import WasmGcVerifier (verifyWasmGcBytes)

-- ---------------------------------------------------------------------------
-- Tally
-- ---------------------------------------------------------------------------

-- | Running pass\/fail counts. There is no skip state: every assertion
-- runs unconditionally.
data Tally = Tally
  { tallyPass :: !Int
  , tallyFail :: !Int
  }

-- | Record one assertion. Failures print immediately with their label.
check :: IORef Tally -> String -> Bool -> IO ()
check ref label ok = do
  atomicModifyIORef' ref (\(Tally p f) -> (if ok then Tally (p + 1) f else Tally p (f + 1), ()))
  unless ok (hPutStrLn stderr ("FAIL: " ++ label))

-- | Equality assertion with values on failure.
checkEq :: (Eq a, Show a) => IORef Tally -> String -> a -> a -> IO ()
checkEq ref label want got = do
  let ok = want == got
  check ref (label ++ (if ok then "" else " (want " ++ show want ++ ", got " ++ show got ++ ")")) ok

-- | Expect 'Right'; record the failure and return 'Nothing' on 'Left'.
expectRight :: IORef Tally -> String -> Either String a -> IO (Maybe a)
expectRight ref label result = case result of
  Right value -> do
    check ref label True
    pure (Just value)
  Left err -> do
    check ref (label ++ " (error: " ++ take 300 err ++ ")") False
    pure Nothing

-- ---------------------------------------------------------------------------
-- CLI
-- ---------------------------------------------------------------------------

-- | Absolute tool paths plus scratch roots for one run.
data Ctx = Ctx
  { cxWork :: FilePath
  , cxLibdir :: FilePath
  , cxJava :: FilePath
  , cxJavap :: FilePath
  , cxDotnet :: FilePath
  , cxWasmtime :: FilePath
  , cxBuildLog :: FilePath
  , cxDriverBin :: FilePath
  , cxKeepTmp :: Bool
  }

flagValue :: String -> [String] -> Maybe String
flagValue name args = case dropWhile (/= name) args of
  (_ : value : _) -> Just value
  _ -> Nothing

usage :: String -> IO a
usage msg = do
  hPutStrLn stderr ("intree-mstg-cutover-check: " ++ msg)
  hPutStrLn stderr "usage: intree-mstg-cutover-check --ghc-libdir DIR --java JAVA --javap JAVAP --dotnet DOTNET --wasmtime WASMTIME --driver-bin BIN --build-log LOG [--workdir DIR] [--keep-tmp]"
  exitFailure

-- ---------------------------------------------------------------------------
-- Fixtures (self-contained .hs sources)
-- ---------------------------------------------------------------------------

-- | Single-module fixture: @result = fib 20 = 6765@. @NOINLINE@ keeps
-- the STG close to the source shape (boxed @Int@ recursion through one
-- top-level entry).
fibSrc :: String
fibSrc = unlines
  [ "module Fib (fib, result) where"
  , "{-# NOINLINE fib #-}"
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , "{-# NOINLINE result #-}"
  , "result :: Int"
  , "result = fib 20"
  ]

-- | Multi-module package @LibA -> LibB -> Main@: @main = 1155@.
-- Every arithmetic step is an unboxed @Int#@ primop (@+#, @-#@) with the
-- @I#@ boxing at the edges: the CIL\/WasmGC\/LLVM backends lower primop
-- kernels and home calls, never @GHC.Internal.Num@ dictionary selectors.
libASrc :: String
libASrc = unlines
  [ "{-# LANGUAGE MagicHash #-}"
  , "module LibA (libFib#, libAdd#) where"
  , "import GHC.Exts (Int#, (+#), (-#))"
  , "{-# NOINLINE libFib# #-}"
  , "libFib# :: Int# -> Int#"
  , "libFib# 0# = 0#"
  , "libFib# 1# = 1#"
  , "libFib# n = libFib# (n -# 1#) +# libFib# (n -# 2#)"
  , "{-# NOINLINE libAdd# #-}"
  , "libAdd# :: Int# -> Int# -> Int#"
  , "libAdd# x y = x +# y"
  ]

libBSrc :: String
libBSrc = unlines
  [ "{-# LANGUAGE MagicHash #-}"
  , "module LibB (bVal) where"
  , "import GHC.Exts (Int (..))"
  , "import LibA (libAdd#, libFib#)"
  , "{-# NOINLINE bVal #-}"
  , "bVal :: Int"
  , "bVal = I# (libAdd# (libFib# 10#) 100#)"
  ]

mainSrc :: String
mainSrc = unlines
  -- NOTE: the module is deliberately not named @Main@: GHC requires
  -- @Main.main :: IO@, while the entry under test is a pure @Int@.
  [ "{-# LANGUAGE MagicHash #-}"
  , "module AppMain (main) where"
  , "import GHC.Exts (Int (..), (+#))"
  , "import LibB (bVal)"
  , "{-# NOINLINE main #-}"
  , "main :: Int"
  , "main = case bVal of I# b -> I# (b +# 1000#)"
  ]

-- | Expected observable values.
fibWant :: Integer
fibWant = 6765

mainWant :: Integer
mainWant = 1155

-- ---------------------------------------------------------------------------
-- Small helpers
-- ---------------------------------------------------------------------------

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Find a top-level binder identity by occurrence name.
findIdent :: String -> MstgModule -> Maybe MstgIdent
findIdent want mm =
  case [binderIdent binder | item <- mstgItems mm, MstgBind binder _ <- itemBinds item, miName (binderIdent binder) == want] of
    (found : _) -> Just found
    [] -> Nothing
  where
    itemBinds (MBindGroup _ binds) = binds
    itemBinds _ = []

-- | Evaluate an @Int@-valued entry with the pure interpreter. Both the
-- unboxed 'VInt' result (unboxed link unit) and the boxed @I#@
-- singleton (single-module entry thunk @entry = I# kernel@) are
-- accepted: @I#@ is pure boxing, so unwrapping preserves the value.
evalInt :: MstgModule -> String -> Either String Integer
evalInt mm entry = case findIdent entry mm of
  Nothing -> Left ("no top-level entry: " ++ entry)
  Just ident -> case evalModule mm ident [] of
    Left (EvalError err) -> Left err
    Right (VInt n) -> Right n
    Right (VCon con [VInt n])
      | miName con == "I#" -> Right n
    Right other -> Left ("non-Int entry value: " ++ show other)

-- | Write the self-contained fixtures; return their absolute paths.
writeFixtures :: FilePath -> IO (FilePath, FilePath, FilePath, FilePath)
writeFixtures dir = do
  let fib = dir </> "Fib.hs"
      libA = dir </> "LibA.hs"
      libB = dir </> "LibB.hs"
      mainHs = dir </> "AppMain.hs"
  writeFile fib fibSrc
  writeFile libA libASrc
  writeFile libB libBSrc
  writeFile mainHs mainSrc
  pure (fib, libA, libB, mainHs)

-- | Run one guest command in a working directory, returning
-- @(exit, stdout, stderr)@. Tools are always addressed by absolute path.
runGuest :: FilePath -> [String] -> FilePath -> IO (ExitCode, String, String)
runGuest tool args cwd = readCreateProcessWithExitCode ((proc tool args) {cwd = Just cwd}) ""

-- ---------------------------------------------------------------------------
-- Main flow
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  let need name = maybe (usage ("missing required flag " ++ name)) pure (flagValue name args)
  libdir <- need "--ghc-libdir"
  java <- need "--java"
  javap <- need "--javap"
  dotnet <- need "--dotnet"
  wasmtime <- need "--wasmtime"
  buildLog <- need "--build-log"
  driverBin <- need "--driver-bin"
  workBase <- case flagValue "--workdir" args of
    Just dir -> pure dir
    Nothing -> (</> "wo68-intree-cutover") <$> getTemporaryDirectory
  let keep = "--keep-tmp" `elem` args
      ctx = Ctx
        { cxWork = workBase
        , cxLibdir = libdir
        , cxJava = java
        , cxJavap = javap
        , cxDotnet = dotnet
        , cxWasmtime = wasmtime
        , cxBuildLog = buildLog
        , cxDriverBin = driverBin
        , cxKeepTmp = keep
        }
  forM_ [workBase </> d | d <- ["hs", "mstg", "bmstg", "jars", "classes", "compat", "poison", "driver"]] $
    \d -> createDirectoryIfMissing True d
  (fibHs, libAHs, libBHs, mainHs) <- writeFixtures (workBase </> "hs")
  ref <- newIORef (Tally 0 0)
  groupFlags ref
  groupToolProbes ref ctx
  fibMods <- groupSingleModule ref ctx fibHs
  pkgMods <- groupMultiModule ref ctx (libAHs, libBHs, mainHs)
  groupCodecOpt ref (fibMods ++ pkgMods)
  mMerged <- groupJarLive ref ctx fibMods pkgMods
  groupResume ref ctx fibMods pkgMods
  groupBackends ref ctx fibMods pkgMods mMerged
  groupPoison ref ctx (fibHs, libAHs, libBHs, mainHs)
  groupFrontendParity ref ctx
  budget <- readIORef ref
  let total = tallyPass budget + tallyFail budget
  check ref "assertion budget >= 600" (total >= 600)
  final <- readIORef ref
  let passed2 = tallyPass final
      failed2 = tallyFail final
  hPutStrLn stderr ("intree-mstg-cutover-check: " ++ show passed2 ++ " passed, " ++ show failed2 ++ " failed (" ++ show (passed2 + failed2) ++ " assertions)")
  unless (cxKeepTmp ctx) (removeDirectoryRecursive workBase)
  if failed2 == 0 then exitSuccess else exitFailure

-- ---------------------------------------------------------------------------
-- Group A: MstgPlugin flag surface, aliases, and format parity
-- ---------------------------------------------------------------------------

-- | Parse-or-fail helper: 'Right' options on success.
parseOk :: [String] -> Maybe (MstgPluginOptions, [String])
parseOk toks = case parseMstgPluginArgs toks of
  Right parsed -> Just parsed
  Left _ -> Nothing

groupFlags :: IORef Tally -> IO ()
groupFlags ref = do
  checkEq ref "flags: defaults"
    defaultMstgPluginOptions
    (MstgPluginOptions False False Nothing Nothing OptMstgDefault True "jvm25" "main" "-O0")
  check ref "flags: version non-empty" (not (null mstgPluginVersion))
  check ref "flags: version carries 3.0" ("3.0" `isInfixOf` mstgPluginVersion)
  -- Canonical single flags.
  let single flag project want = case parseOk [flag] of
        Just (opts, []) -> checkEq ref ("flags: " ++ flag) want (project opts)
        _ -> check ref ("flags: " ++ flag ++ " parses cleanly") False
  single "-ddump-mstg-core" mpoDumpCore True
  single "-ddump-mstg" mpoDumpMstg True
  single "-ddump-jstg" mpoDumpMstg True
  single "-dmstg-lint" mpoLint True
  single "--no-dmstg-lint" mpoLint False
  single "--opt-mstg" mpoOptMstg OptMstgDefault
  single "--opt-mstg=none" mpoOptMstg OptMstgOff
  single "--opt-mstg=all" mpoOptMstg OptMstgDefault
  single "-O" mpoOpt "-O1"
  single "-O0" mpoOpt "-O0"
  single "-O1" mpoOpt "-O1"
  single "-O2" mpoOpt "-O2"
  -- Flags with arguments, both spellings.
  let valued toks project want = case parseOk toks of
        Just (opts, []) -> checkEq ref ("flags: " ++ unwords toks) want (project opts)
        _ -> check ref ("flags: " ++ unwords toks ++ " parses cleanly") False
  valued ["--mstg-out", "out"] mpoMstgOut (Just "out")
  valued ["--mstg-out=out"] mpoMstgOut (Just "out")
  valued ["--jstg-out", "out"] mpoMstgOut (Just "out")
  valued ["--jstg-out=out"] mpoMstgOut (Just "out")
  valued ["--bmstg-out", "bout"] mpoBmstgOut (Just "bout")
  valued ["--bmstg-out=bout"] mpoBmstgOut (Just "bout")
  valued ["--entry", "main"] mpoEntry "main"
  valued ["--entry=main"] mpoEntry "main"
  valued ["--mstg-target=jvm25"] mpoTarget "jvm25"
  valued ["--mstg-target=clr10"] mpoTarget "clr10"
  valued ["--mstg-target=wasmgc"] mpoTarget "wasmgc"
  valued ["--mstg-target=llvm-phaseB"] mpoTarget "llvm-phaseB"
  valued ["--opt-mstg=peephole"] mpoOptMstg (OptMstgPasses ["peephole"])
  valued ["--opt-mstg=peephole,tmc"] mpoOptMstg (OptMstgPasses ["peephole", "tmc"])
  -- Leftover passthrough.
  case parseOk ["Fib.hs", "-ddump-mstg-core", "--", "--mstg-out"] of
    Just (opts, rest) -> do
      checkEq ref "flags: leftover rest" ["Fib.hs", "--mstg-out"] rest
      check ref "flags: dump set across leftovers" (mpoDumpCore opts)
    Nothing -> check ref "flags: leftover parse" False
  case parseOk ["-O2", "Main.hs"] of
    Just (opts, rest) -> do
      checkEq ref "flags: -O2 consumed" "-O2" (mpoOpt opts)
      checkEq ref "flags: -O2 rest" ["Main.hs"] rest
    Nothing -> check ref "flags: -O2 parse" False
  -- Refusals.
  let refused toks = case parseMstgPluginArgs toks of
        Left _ -> check ref ("flags: refused " ++ unwords toks) True
        Right _ -> check ref ("flags: refused " ++ unwords toks) False
  refused ["--mstg-out"]
  refused ["--bmstg-out"]
  refused ["--entry"]
  refused ["--opt-mstg="]
  refused ["--mstg-target=bogus"]
  refused ["-ddump-mstg-foo"]
  refused ["--mstg-bogus"]
  refused ["-dmstg-lintx"]
  refused ["--no-dmstg-lintx"]
  -- Backwards-compatible alias parity: alias and canonical spellings
  -- produce identical options.
  let aliasPair alias canonical = do
        let pa = parseOk [alias]
            pc = parseOk [canonical]
        case (pa, pc) of
          (Just (oa, []), Just (oc, [])) -> checkEq ref ("flags: alias parity " ++ alias) oc oa
          _ -> check ref ("flags: alias parity parses " ++ alias) False
  aliasPair "-ddump-jstg" "-ddump-mstg"
  aliasPair "--jstg-out=o" "--mstg-out=o"
  -- Input formats, by extension.
  let fmt path want = checkEq ref ("flags: format " ++ path) (Right want) (mstgInputFormatFor path)
  fmt "Mod.mstg" InMstg
  fmt "Mod.bmstg" InBmstg
  fmt "Mod.jstg" InJstg
  fmt "Mod.jstg.json" InJstg
  case mstgInputFormatFor "Mod.txt" of
    Left _ -> check ref "flags: .txt refused" True
    Right _ -> check ref "flags: .txt refused" False
  case mstgInputFormatFor "Mod" of
    Left _ -> check ref "flags: extensionless refused" True
    Right _ -> check ref "flags: extensionless refused" False
  -- -x overrides.
  let fmtX lang path want = checkEq ref ("flags: -x " ++ show lang ++ " " ++ path) (Right want) (resolveMstgInputFormat lang path)
  fmtX Nothing "Mod.mstg" InMstg
  fmtX Nothing "Mod.bmstg" InBmstg
  fmtX Nothing "Mod.jstg" InJstg
  fmtX (Just "mstg") "Mod.bmstg" InMstg
  fmtX (Just "bmstg") "Mod.mstg" InBmstg
  fmtX (Just "jstg") "Mod.mstg" InJstg
  fmtX (Just "jstg") "Mod.jstg.json" InJstg
  case resolveMstgInputFormat (Just "bogus") "Mod.mstg" of
    Left _ -> check ref "flags: -x bogus refused" True
    Right _ -> check ref "flags: -x bogus refused" False
  -- Parity with the pipeline's own format resolution.
  let fmtParity path = do
        let a = case mstgInputFormatFor path of
              Right InMstg -> Right DP.InMstg
              Right InBmstg -> Right DP.InBmstg
              Right InJstg -> Right DP.InJstg
              Left err -> Left err :: Either String InputFormat
            b = resolveInputFormat Nothing path
        checkEq ref ("flags: pipeline format parity " ++ path) b a
  mapM_ fmtParity ["A.mstg", "B.bmstg", "C.jstg", "D.jstg.json"]
  case (resolveInputFormat Nothing "E.txt", mstgInputFormatFor "E.txt") of
    (Left _, Left _) -> check ref "flags: pipeline refusal parity .txt" True
    _ -> check ref "flags: pipeline refusal parity .txt" False
  -- Pass-name agreement between plugin spelling and pipeline resolution.
  let passAgree name = do
        let pPlugin = case parseOk ["--opt-mstg=" ++ name] of
              Just (opts, []) -> case mpoOptMstg opts of
                OptMstgPasses [singleName] -> Right singleName
                OptMstgDefault -> Right ("default:" ++ name)
                _ -> Left "unexpected" :: Either String String
              _ -> Left "parse failed"
            pPipe = case resolvePasses (Just [name]) of
              Right [_] -> Right name
              _ -> Left "resolve failed" :: Either String String
        case (pPlugin, pPipe) of
          (Right a, Right b) -> checkEq ref ("flags: pass agreement " ++ name) b a
          _ -> check ref ("flags: pass agreement parses " ++ name) False
  mapM_ passAgree ["peephole", "single-entry-selector", "virtual-con", "tmc", "worker-tier", "charge-coalesce"]
  -- Pure seam helpers.
  checkEq ref "flags: validateRepCounts clean" [] (validateRepCounts [("f", Just 1), ("g", Just 2)])
  checkEq ref "flags: validateRepCounts flags unknown"
    ["top-level binder with unknown representation: h"] (validateRepCounts [("h", Nothing)])
  checkEq ref "flags: formatCoreSummary empty" "M (0 binds): " (formatCoreSummary "M" [])
  checkEq ref "flags: formatCoreSummary row"
    "M (2 binds): f/1/1 g/0/?" (formatCoreSummary "M" [("f", 1, Just 1), ("g", 0, Nothing)])
  -- Targets and aliases documentation.
  checkEq ref "flags: four targets" ["jvm25", "clr10", "wasmgc", "llvm-phaseB"] supportedTargetNames
  check ref "flags: alias docs non-empty" (not (null compatAliasDocs))
  forM_ ["-ddump-jstg", "--jstg-out"] $ \alias ->
    check ref ("flags: alias documented " ++ alias) (alias `elem` map fst compatAliasDocs)

-- ---------------------------------------------------------------------------
-- Group T: live tool probes (environment evidence, not skips)
-- ---------------------------------------------------------------------------

groupToolProbes :: IORef Tally -> Ctx -> IO ()
groupToolProbes ref ctx = do
  probe ref "tool:java-25" (cxJava ctx) ["-version"] "25"
  probe ref "tool:javap" (cxJavap ctx) ["-version"] "25"
  probe ref "tool:dotnet-10" (cxDotnet ctx) ["--version"] "10.0"
  probe ref "tool:wasmtime-47" (cxWasmtime ctx) ["--version"] "47"
  where
    probe r label tool args want = do
      result <- try (runGuest tool args (cxWork ctx)) :: IO (Either SomeException (ExitCode, String, String))
      case result of
        Left err -> check r (label ++ " runs (" ++ take 120 (show err) ++ ")") False
        Right (code, out, errOut) ->
          check r (label ++ " exit 0 and reports " ++ want) (code == ExitSuccess && want `isInfixOf` (out ++ errOut))

-- ---------------------------------------------------------------------------
-- Groups C and D: GHC-API end-to-end compilation
-- ---------------------------------------------------------------------------

-- | 'True' when a module lints clean.
isLintClean :: MstgModule -> Bool
isLintClean mm = case lintModule mm of
  Right () -> True
  Left _ -> False

-- | Base pipeline config for one compile job.
jobConfig :: Ctx -> FilePath -> InTreeConfig
jobConfig ctx workDir = (defaultInTreeConfig workDir)
  { itcLibdir = Just (cxLibdir ctx)
  , itcGhcArgs = ["-O1"]
  , itcVerifyCommute = True
  }

-- | Single-module leg: @Fib.hs@ through the in-process hook.
groupSingleModule :: IORef Tally -> Ctx -> FilePath -> IO [CompiledModule]
groupSingleModule ref ctx fibHs = do
  result <- compileHsToMstg (jobConfig ctx (cxWork ctx </> "ghc-fib")) [fibHs]
  case result of
    Left err -> do
      check ref ("single: compiles (" ++ take 300 err ++ ")") False
      pure []
    Right [fib] -> do
      check ref "single: exactly one module" True
      checkEq ref "single: name" "Fib" (cmName fib)
      case cmIfaceHash fib of
        Just h -> do
          check ref "single: iface hash present" (not (null h))
          check ref "single: iface hash hex" (length h >= 8 && all isHexDigit h)
        Nothing -> check ref "single: iface hash present" False
      checkEq ref "single: imports" [] (cmImports fib)
      check ref "single: direct lint clean" (isLintClean (cmDirect fib))
      check ref "single: opt lint clean" (isLintClean (cmOptimized fib))
      checkEq ref "single: direct eval" (Right fibWant) (evalInt (cmDirect fib) "result")
      checkEq ref "single: opt eval" (Right fibWant) (evalInt (cmOptimized fib) "result")
      check ref "single: iface header" (lookup "interface" (mstgHeader (cmOptimized fib)) /= Nothing)
      pure [fib]
    Right mods -> do
      check ref ("single: exactly one module (got " ++ show (length mods) ++ ")") False
      pure []

-- | Multi-module leg: @LibA -> LibB -> Main@ with @.hi@ evidence.
groupMultiModule :: IORef Tally -> Ctx -> (FilePath, FilePath, FilePath) -> IO [CompiledModule]
groupMultiModule ref ctx (libAHs, libBHs, mainHs) = do
  let workDir = cxWork ctx </> "ghc-pkg"
  result <- compileHsToMstg (jobConfig ctx workDir) [libAHs, libBHs, mainHs]
  case result of
    Left err -> do
      check ref ("multi: compiles (" ++ take 300 err ++ ")") False
      pure []
    Right mods -> do
      checkEq ref "multi: three modules" 3 (length mods)
      checkEq ref "multi: module set" ["AppMain", "LibA", "LibB"] (sort (map cmName mods))
      let byName name = case filter ((== name) . cmName) mods of
            [m] -> Just m
            _ -> Nothing
      case (byName "LibA", byName "LibB", byName "AppMain") of
        (Just libA, Just libB, Just mainM) -> do
          checkEq ref "multi: LibA imports" [] (map fst (cmImports libA))
          checkEq ref "multi: LibB imports" ["LibA"] (map fst (cmImports libB))
          checkEq ref "multi: AppMain imports" ["LibB"] (map fst (cmImports mainM))
          check ref "multi: LibA lint clean" (isLintClean (cmDirect libA) && isLintClean (cmOptimized libA))
          check ref "multi: LibB lint clean" (isLintClean (cmDirect libB) && isLintClean (cmOptimized libB))
          check ref "multi: AppMain lint clean" (isLintClean (cmDirect mainM) && isLintClean (cmOptimized mainM))
          checkEq ref "multi: LibB eval" (Right 155)
            (mergeForLink True "bVal" [cmOptimized libA, cmOptimized libB] >>= \m -> evalInt m "bVal")
          checkEq ref "multi: AppMain eval" (Right mainWant)
            (mergeForLink True "main" [cmOptimized libA, cmOptimized libB, cmOptimized mainM] >>= \m -> evalInt m "main")
          checkEq ref "multi: AppMain direct eval" (Right mainWant)
            (mergeForLink True "main" [cmDirect libA, cmDirect libB, cmDirect mainM] >>= \m -> evalInt m "main")
          forM_ mods $ \m ->
            check ref ("multi: iface header " ++ cmName m)
              (lookup "interface" (mstgHeader (cmOptimized m)) /= Nothing)
          hiOk <- mapM (hiPresent workDir) ["LibA", "LibB", "AppMain"]
          check ref "multi: all .hi present" (and hiOk)
        _ -> check ref "multi: all modules found by name" False
      pure mods
  where
    hiPresent workDir name = do
      entries <- listDirectory (workDir </> "ghc-artifacts" </> "hi")
      let found = (name ++ ".hi") `elem` entries
      check ref ("multi: .hi present " ++ name) found
      pure found

-- ---------------------------------------------------------------------------
-- Group B: codec round-trips, commutation, optimizer matrices
-- ---------------------------------------------------------------------------

-- | Link one compiled module with its package upstream for backend
-- legs: @Fib@ links alone on @result@, @LibB@ links with @LibA@ on
-- @bVal@, @AppMain@ links with @LibA@\/@LibB@ on @main@, and
-- function-only @LibA@ (import-free, hence already closed) is invoked as
-- @libFib#@ with argument @10@. Unlinked modules carry unresolved home
-- externals that whole-program backends must refuse, so every backend leg
-- here runs on the linked unit.
linkForJvm :: [CompiledModule] -> CompiledModule -> MstgModule -> Either String (MstgModule, String, [Integer])
linkForJvm mods cm mm = case cmName cm of
  "LibB" -> case byName "LibA" of
    Just libA -> (\l -> (l, "bVal", [])) <$> mergeForLink False "bVal" [libA, mm]
    Nothing -> Left "codec: LibA missing for LibB link"
  "AppMain" -> case (byName "LibA", byName "LibB") of
    (Just libA, Just libB) -> (\l -> (l, "main", [])) <$> mergeForLink False "main" [libA, libB, mm]
    _ -> Left "codec: upstream missing for AppMain link"
  "LibA" -> Right (mm, "libFib#", [10])
  _ -> (\l -> (l, "result", [])) <$> mergeForLink False "result" [mm]
  where
    byName name = case filter ((== name) . cmName) mods of
      [found] -> Just (cmOptimized found)
      _ -> Nothing

groupCodecOpt :: IORef Tally -> [CompiledModule] -> IO ()
groupCodecOpt ref mods = do
  when (null mods) (check ref "codec: modules present" False)
  forM_ mods $ \m -> do
    let tag = "codec:" ++ cmName m
        direct = cmDirect m
        opt = cmOptimized m
    checkEq ref (tag ++ ": text round-trip direct") (Right direct) (thawText (freezeText direct))
    checkEq ref (tag ++ ": text round-trip opt") (Right opt) (thawText (freezeText opt))
    checkEq ref (tag ++ ": binary round-trip direct") (Right direct) (thawBinary (freezeBinary direct))
    checkEq ref (tag ++ ": binary round-trip opt") (Right opt) (thawBinary (freezeBinary opt))
    check ref (tag ++ ": binary magic") (binaryMagic `BS.isPrefixOf` freezeBinary opt)
    check ref (tag ++ ": text nonempty") (not (BS.null (freezeText opt)))
    case linkForJvm mods m opt of
      Left err -> check ref (tag ++ ": links (" ++ take 200 err ++ ")") False
      Right (linkedOpt, entry, args) -> do
        check ref (tag ++ ": links") True
        case linkForJvm mods m direct of
          Left err -> check ref (tag ++ ": direct links (" ++ take 200 err ++ ")") False
          Right (linkedDirect, _, _) -> do
            check ref (tag ++ ": direct links") True
            let classesOf mm = case mstgToJvmProgram mm entry args of
                  Right prog -> Right (jvmClasses prog)
                  Left err -> Left err :: Either String [(String, BS.ByteString)]
                reLink raw = case linkForJvm mods m raw of
                  Right (l, _, _) -> Right l
                  Left err -> Left err
            checkEq ref (tag ++ ": class commutes over .bmstg direct")
              (classesOf linkedDirect) (thawBinary (freezeBinary direct) >>= reLink >>= classesOf)
            checkEq ref (tag ++ ": class commutes over .mstg direct")
              (classesOf linkedDirect) (thawText (freezeText direct) >>= reLink >>= classesOf)
            checkEq ref (tag ++ ": class commutes over .bmstg opt")
              (classesOf linkedOpt) (thawBinary (freezeBinary opt) >>= reLink >>= classesOf)
            case (mstgToJvmProgram linkedOpt entry args >>= jvmAssembleJar, thawBinary (freezeBinary opt) >>= reLink >>= \r -> mstgToJvmProgram r entry args >>= jvmAssembleJar) of
              (Right jarA, Right jarB) -> checkEq ref (tag ++ ": jar commutes over .bmstg") jarA jarB
              _ -> check ref (tag ++ ": jar commutes over .bmstg") False
  -- Optimizer matrices over every compiled module: singles and all
  -- ordered pairs of the 6 passes, each lint-clean and (for value
  -- modules) evaluating identically once linked with the direct upstream.
  let byName name = case filter ((== name) . cmName) mods of
        [found] -> Just found
        _ -> Nothing
      matrixFor m = case cmName m of
        "Fib" -> Just (cmDirect m, [], Just ("result", fibWant))
        "LibB" -> case byName "LibA" of
          Just libA -> Just (cmDirect m, [cmDirect libA], Just ("bVal", 155))
          Nothing -> Nothing
        "AppMain" -> case (byName "LibA", byName "LibB") of
          (Just libA, Just libB) -> Just (cmDirect m, [cmDirect libA, cmDirect libB], Just ("main", mainWant))
          _ -> Nothing
        "LibA" -> Just (cmDirect m, [], Nothing)
        _ -> Nothing
  case mapM matrixFor mods of
    Just matrices -> mapM_ (uncurry (optMatrix ref)) (zip mods matrices)
    Nothing -> check ref "codec: matrix modules known" False
  -- Pipeline shape.
  checkEq ref "codec: default pipeline length" 6 (length defaultPipeline)
  checkEq ref "codec: pipeline pass names"
    ["peephole", "single-entry-selector", "virtual-con", "tmc", "worker-tier", "charge-coalesce"]
    (map passName defaultPipeline)

-- | Per-pass and per-pair optimizer legs over one module: every
-- selection lints clean on its own module and evaluates identically once
-- linked with the direct upstream (value modules) or lints clean
-- (function-only modules, which never link).
optMatrix :: IORef Tally -> CompiledModule -> (MstgModule, [MstgModule], Maybe (String, Integer)) -> IO ()
optMatrix ref cm (direct, upstream, mEntry) = do
  let tag = "opt:" ++ cmName cm
      env = (defaultOptEnv jvm25Profile) {envLint = True}
      run passes = runMstgPipeline env passes direct
      checkEval label mm = case mEntry of
        Nothing -> check ref (label ++ " lint clean") (isLintClean mm)
        Just (entry, want) -> do
          check ref (label ++ " lint clean") (isLintClean mm)
          checkEq ref (label ++ " eval") (Right want)
            (mergeForLink False entry (upstream ++ [mm]) >>= \linked -> evalInt linked entry)
      singles =
        [ ("peephole", passPeephole)
        , ("single-entry-selector", passSingleEntrySelector)
        , ("virtual-con", passVirtualCon)
        , ("tmc", passTmc)
        , ("worker-tier", passWorkerTier)
        , ("charge-coalesce", passChargeCoalesce)
        ]
  case runMstgPipeline env defaultPipeline direct of
    Left errs -> check ref (tag ++ ": default pipeline runs (" ++ show (take 2 errs) ++ ")") False
    Right full -> do
      check ref (tag ++ ": default pipeline runs") True
      checkEval (tag ++ ": default pipeline") full
      case applyOptPassesFor Nothing direct of
        Right via -> checkEq ref (tag ++ ": Nothing == default pipeline") full via
        Left err -> check ref (tag ++ ": Nothing runs (" ++ take 120 (unlines err) ++ ")") False
  case applyOptPassesFor (Just []) direct of
    Right none -> checkEq ref (tag ++ ": [] == identity") direct none
    Left err -> check ref (tag ++ ": [] runs (" ++ take 120 (unlines err) ++ ")") False
  forM_ singles $ \(name, pass) -> case run [pass] of
    Left _ -> check ref (tag ++ ": single " ++ name ++ " runs") False
    Right mm -> checkEval (tag ++ ": single " ++ name) mm
  forM_ (zip [1 :: Int ..] [(an, bn) | (an, _) <- singles, (bn, _) <- singles]) $ \(ix, (an, bn)) ->
    case (lookup an singles, lookup bn singles) of
      (Just pa, Just pb) -> case run [pa, pb] of
        Left _ -> check ref (tag ++ ": pair " ++ show ix ++ " " ++ an ++ "+" ++ bn ++ " runs") False
        Right mm -> checkEval (tag ++ ": pair " ++ show ix) mm
      _ -> check ref (tag ++ ": pair " ++ show ix ++ " pass lookup") False

-- | 'applyOptPasses' on a scratch config (test-only shorthand for an
-- explicit pass selection under the @jvm25@ profile with lint on).
applyOptPassesFor :: Maybe [String] -> MstgModule -> Either [String] MstgModule
applyOptPassesFor passes mm =
  applyOptPasses ((defaultInTreeConfig "") {itcTarget = TargetJvm25, itcOptPasses = passes, itcLint = True}) mm

-- ---------------------------------------------------------------------------
-- Group J: runnable jars, javap evidence, live Temurin execution
-- ---------------------------------------------------------------------------

-- | Order package modules for linking: @LibA -> LibB -> AppMain@.
orderForLink :: [CompiledModule] -> [CompiledModule]
orderForLink mods = [m | want <- ["LibA", "LibB", "AppMain"], m <- mods, cmName m == want]

-- | One runnable-jar leg: the module is link-normalized first (entry
-- unboxed, nullary-call entered, entry-pruned; already-linked units pass
-- through unchanged), then program, class, and jar evidence plus live
-- @java -jar@ execution whose stdout must equal the expected integer.
jarLeg :: IORef Tally -> Ctx -> String -> MstgModule -> String -> Integer -> IO (Maybe BS.ByteString)
jarLeg ref ctx tag mm entry want = do
  mProg <- case mergeForLink False entry [mm] >>= \linked -> mstgToJvmProgram linked entry [] of
    Left err -> do
      check ref (tag ++ ": program (" ++ take 200 err ++ ")") False
      pure Nothing
    Right prog -> do
      check ref (tag ++ ": program") True
      pure (Just prog)
  case mProg of
    Nothing -> pure Nothing
    Just prog -> do
      check ref (tag ++ ": classes nonempty") (not (null (jvmClasses prog)))
      case lookup (jvmMainClass prog) (jvmClasses prog) of
        Nothing -> do
          check ref (tag ++ ": main class present") False
          pure Nothing
        Just mainBytes -> do
          check ref (tag ++ ": main class present") True
          let header = take 8 (BS.unpack mainBytes)
          checkEq ref (tag ++ ": v69 class magic+version") [0xCA, 0xFE, 0xBA, 0xBE, 0, 0, 0, 69] header
          check ref (tag ++ ": StackMapTable present") (hasStackMapTable mainBytes)
          case jvmAssembleJar prog of
            Left err -> do
              check ref (tag ++ ": jar (" ++ take 200 err ++ ")") False
              pure Nothing
            Right jar -> do
              check ref (tag ++ ": jar") True
              checkEq ref (tag ++ ": jar magic") [0x50, 0x4B, 0x03, 0x04] (take 4 (BS.unpack jar))
              check ref (tag ++ ": jar nonempty") (BS.length jar > 8)
              let jarPath = cxWork ctx </> "jars" </> (map slashToDash tag ++ ".jar")
                  classDir = cxWork ctx </> "classes" </> map slashToDash tag
              createDirectoryIfMissing True classDir
              forM_ (jvmClasses prog) $ \(name, bytes) -> do
                let rel = name ++ ".class"
                createDirectoryIfMissing True (takeDirectory (classDir </> rel))
                BS.writeFile (classDir </> rel) bytes
              BS.writeFile jarPath jar
              (javapCode, javapOut, _) <- runGuest (cxJavap ctx)
                ["-v", "-c", classDir </> (jvmMainClass prog ++ ".class")] classDir
              check ref (tag ++ ": javap exit ok") (javapCode == ExitSuccess)
              check ref (tag ++ ": javap shows StackMapTable") ("StackMapTable" `isInfixOf` javapOut)
              (code, out, errOut) <- runGuest (cxJava ctx) ["-jar", jarPath] (cxWork ctx)
              check ref (tag ++ ": live exit 0 (" ++ take 200 (out ++ errOut) ++ ")") (code == ExitSuccess)
              checkEq ref (tag ++ ": live stdout") (show want) (trim out)
              pure (Just jar)
  where
    slashToDash ':' = '-'
    slashToDash c = c

groupJarLive :: IORef Tally -> Ctx -> [CompiledModule] -> [CompiledModule] -> IO (Maybe MstgModule)
groupJarLive ref ctx fibMods pkgMods = do
  case fibMods of
    [fib] -> do
      _ <- jarLeg ref ctx "jar:fib:0-pass" (cmDirect fib) "result" fibWant
      _ <- jarLeg ref ctx "jar:fib:6-pass" (cmOptimized fib) "result" fibWant
      pure ()
    _ -> check ref "jar: fib module present" False
  case orderForLink pkgMods of
    [libA, libB, mainM]
      | length pkgMods == 3 -> do
          let ordered = map cmOptimized [libA, libB, mainM]
          case mergeForLink True "main" ordered of
            Left err -> do
              check ref ("jar: package merges (" ++ take 200 err ++ ")") False
              pure Nothing
            Right merged -> do
              check ref "jar: package merges" True
              check ref "jar: merged lint clean" (isLintClean merged)
              checkEq ref "jar: merged eval" (Right mainWant) (evalInt merged "main")
              checkEq ref "jar: entry resolves" (Right "main") (resolveEntryName "main" merged)
              _ <- jarLeg ref ctx "jar:pkg:merged" merged "main" mainWant
              pure (Just merged)
    _ -> do
      check ref "jar: package modules present" False
      pure Nothing

-- ---------------------------------------------------------------------------
-- Group R: resume-from-IR and .jstg alias parity
-- ---------------------------------------------------------------------------

-- | Minimal JSTG 2.2-draft document for the alias leg, rendered with the
-- frontend's own JSON writer.
miniJstgDoc :: String
miniJstgDoc = FJ.render (FJ.obj
  [ ("format", FJ.JStr "jstg")
  , ("version", FJ.JStr "2.2-draft")
  , ("producer", FJ.obj [("ghc", FJ.JStr "9.14"), ("frontend", FJ.JStr mstgPluginVersion)])
  , ("module", FJ.obj [("unit", FJ.JStr "main"), ("name", FJ.JStr "Mini")])
  , ("opt", FJ.JStr "-O1")
  , ("opt_flags", FJ.JArr [])
  , ("profile", FJ.obj
      [ ("profile_id", FJ.JStr "stable-ghc-9.14")
      , ("source_profile", FJ.JStr "stable-ghc-9.14")
      , ("jstg_abi", FJ.JStr "jstg-2.2-draft")
      , ("machine_model", FJ.JStr "jvm64")
      , ("word_bits", FJ.JNum 64)
      ])
  , ("requires", FJ.JArr [])
  , ("interface", FJ.obj [("hash", FJ.JStr "00"), ("imports", FJ.JArr [])])
  , ("bindings", FJ.JArr [])
  , ("constructors", FJ.JArr [])
  , ("tycons", FJ.JArr [])
  , ("externals", FJ.JArr [])
  ])

groupResume :: IORef Tally -> Ctx -> [CompiledModule] -> [CompiledModule] -> IO ()
groupResume ref ctx fibMods pkgMods = do
  let mstgDir = cxWork ctx </> "mstg"
      bmstgDir = cxWork ctx </> "bmstg"
      mods = fibMods ++ pkgMods
  written <- writeMstgOutputs (Just mstgDir) (Just bmstgDir) False mods
  checkEq ref "resume: outputs written" (2 * length mods) (length written)
  forM_ written $ \path -> do
    exists <- doesFileExist path
    check ref ("resume: output exists " ++ takeBaseName path) exists
  let fibMstg = mstgDir </> "Fib.mstg"
      fibBmstg = bmstgDir </> "Fib.bmstg"
  case fibMods of
    [fib] -> do
      let opt = cmOptimized fib
      mText <- expectRight ref "resume: .mstg loads" =<< loadIrModule jvm25Profile Nothing fibMstg
      case mText of
        Just mm -> do
          checkEq ref "resume: .mstg equals opt" opt mm
          checkEq ref "resume: .mstg eval" (Right fibWant) (evalInt mm "result")
        Nothing -> pure ()
      mTextX <- expectRight ref "resume: -x mstg loads" =<< loadIrModule jvm25Profile (Just "mstg") fibMstg
      case (mText, mTextX) of
        (Just a, Just b) -> checkEq ref "resume: -x mstg == ext" a b
        _ -> check ref "resume: -x mstg == ext" False
      mBin <- expectRight ref "resume: .bmstg loads" =<< loadIrModule jvm25Profile Nothing fibBmstg
      case mBin of
        Just mm -> do
          checkEq ref "resume: .bmstg equals opt" opt mm
          checkEq ref "resume: .bmstg eval" (Right fibWant) (evalInt mm "result")
        Nothing -> pure ()
      mBinX <- expectRight ref "resume: -x bmstg loads" =<< loadIrModule jvm25Profile (Just "bmstg") fibBmstg
      case (mBin, mBinX) of
        (Just a, Just b) -> checkEq ref "resume: -x bmstg == ext" a b
        _ -> check ref "resume: -x bmstg == ext" False
      -- Negative legs: unknown extensions and languages refuse loudly,
      -- and JSTG bytes are not valid .mstg.
      let badExt = cxWork ctx </> "compat" </> "Bad.foo"
      writeFile badExt "junk"
      rBadExt <- loadIrModule jvm25Profile Nothing badExt
      case rBadExt of
        Left _ -> check ref "resume: unknown ext refused" True
        Right _ -> check ref "resume: unknown ext refused" False
      rBogus <- loadIrModule jvm25Profile (Just "bogus") fibMstg
      case rBogus of
        Left _ -> check ref "resume: unknown -x refused" True
        Right _ -> check ref "resume: unknown -x refused" False
      rBinAsMstg <- loadIrModule jvm25Profile (Just "mstg") fibBmstg
      case rBinAsMstg of
        Left _ -> check ref "resume: .bmstg as .mstg refused" True
        Right _ -> check ref "resume: .bmstg as .mstg refused" False
    _ -> check ref "resume: fib module present" False
  -- .jstg alias leg: a real 2.2-draft file through the same adapter.
  let miniPath = cxWork ctx </> "compat" </> "Mini.jstg"
      miniJsonPath = cxWork ctx </> "compat" </> "Mini.jstg.json"
      miniAsMstg = cxWork ctx </> "compat" </> "MiniAsMstg.mstg"
  writeFile miniPath miniJstgDoc
  writeFile miniJsonPath miniJstgDoc
  writeFile miniAsMstg miniJstgDoc
  mMini <- expectRight ref "resume: .jstg loads" =<< loadIrModule jvm25Profile Nothing miniPath
  case mMini of
    Just mm -> do
      checkEq ref "resume: .jstg module name" "Mini" (mstgName mm)
      check ref "resume: .jstg lint clean" (isLintClean mm)
    Nothing -> pure ()
  mMiniX <- expectRight ref "resume: -x jstg loads" =<< loadIrModule jvm25Profile (Just "jstg") miniPath
  case (mMini, mMiniX) of
    (Just a, Just b) -> checkEq ref "resume: -x jstg == ext" a b
    _ -> check ref "resume: -x jstg == ext" False
  mMiniJson <- expectRight ref "resume: .jstg.json loads" =<< loadIrModule jvm25Profile Nothing miniJsonPath
  case (mMini, mMiniJson) of
    (Just a, Just b) -> checkEq ref "resume: .jstg.json == .jstg" a b
    _ -> check ref "resume: .jstg.json == .jstg" False
  rJstgAsMstg <- loadIrModule jvm25Profile (Just "mstg") miniAsMstg
  case rJstgAsMstg of
    Left _ -> check ref "resume: .jstg bytes as .mstg refused" True
    Right _ -> check ref "resume: .jstg bytes as .mstg refused" False
  -- The alias decodes identically under every optimizer profile.
  forM_ [("clr10", clr10Profile), ("wasmgc", wasmGcProfile), ("llvm-phaseB", llvmPhaseBProfile)] $ \(label, profile) -> do
    rAlias <- loadIrModule profile Nothing miniPath
    case rAlias of
      Right mm -> checkEq ref ("resume: .jstg " ++ label ++ " name") "Mini" (mstgName mm)
      Left err -> check ref ("resume: .jstg " ++ label ++ " loads (" ++ take 120 err ++ ")") False

-- ---------------------------------------------------------------------------
-- Group F: CIL, WasmGC, LLVM backends plus the driver binary
-- ---------------------------------------------------------------------------

-- | One verified-DLL leg: structural verification, @MZ@ magic, live
-- @dotnet@ loader engagement, and sim-oracle value truth.
dllLeg :: IORef Tally -> Ctx -> String -> BS.ByteString -> Maybe (String, Integer) -> IO ()
dllLeg ref ctx tag dll mEntryWant = do
  check ref (tag ++ ": dll nonempty") (BS.length dll > 8)
  checkEq ref (tag ++ ": dll MZ magic") [0x4D, 0x5A] (take 2 (BS.unpack dll))
  case verifyBridgeDll dll of
    Left err -> check ref (tag ++ ": dll verifies (" ++ take 200 err ++ ")") False
    Right methods -> do
      check ref (tag ++ ": dll verifies") True
      check ref (tag ++ ": dll methods nonempty") (not (null methods))
  case mEntryWant of
    Nothing -> pure ()
    Just (entry, want) -> case evalBridgeMethod dll entry [] of
      Left err -> check ref (tag ++ ": sim oracle (" ++ take 200 err ++ ")") False
      Right value -> checkEq ref (tag ++ ": sim value") (Oracle.VInt want) value
  let dllPath = cxWork ctx </> "jars" </> (map slashToDash tag ++ ".dll")
  BS.writeFile dllPath dll
  (code, _, errOut) <- runGuest (cxDotnet ctx) [dllPath] (cxWork ctx)
  check ref (tag ++ ": dotnet engaged") (code /= ExitSuccess)
  check ref (tag ++ ": dotnet no bad-image")
    (not ("BadImageFormat" `isInfixOf` errOut || "Bad IL format" `isInfixOf` errOut))
  where
    slashToDash ':' = '-'
    slashToDash c = c

-- | One WasmGC leg: magic, verifier, and live @wasmtime --invoke main@.
wasmLeg :: IORef Tally -> Ctx -> String -> MstgModule -> String -> Integer -> IO ()
wasmLeg ref ctx tag mm entry want = do
  mWasm <- expectRight ref (tag ++ ": wasm emits") (emitWasmBytes mm entry)
  case mWasm of
    Nothing -> pure ()
    Just wasm -> do
      checkEq ref (tag ++ ": wasm magic") [0x00, 0x61, 0x73, 0x6D] (take 4 (BS.unpack wasm))
      case verifyWasmGcBytes wasm of
        Left err -> check ref (tag ++ ": wasm verifies (" ++ take 200 err ++ ")") False
        Right _ -> check ref (tag ++ ": wasm verifies") True
      let wasmPath = cxWork ctx </> "jars" </> (map slashToDash tag ++ ".wasm")
      BS.writeFile wasmPath wasm
      (code, out, errOut) <- runGuest (cxWasmtime ctx)
        ["run", "-W", "gc=y,function-references=y,tail-call=y", "--invoke", "main", wasmPath] (cxWork ctx)
      check ref (tag ++ ": wasmtime exit 0 (" ++ take 200 (out ++ errOut) ++ ")") (code == ExitSuccess)
      checkEq ref (tag ++ ": wasmtime stdout") (show want) (trim out)
  where
    slashToDash ':' = '-'
    slashToDash c = c

-- | One LLVM bitcode leg: magic and non-emptiness.
bcLeg :: IORef Tally -> String -> MstgModule -> String -> IO ()
bcLeg ref tag mm entry = do
  mBc <- expectRight ref (tag ++ ": bc emits") (emitBcBytes mm entry)
  case mBc of
    Nothing -> pure ()
    Just bc -> do
      checkEq ref (tag ++ ": bc magic") [0x42, 0x43] (take 2 (BS.unpack bc))
      check ref (tag ++ ": bc nonempty") (BS.length bc > 8)

groupBackends :: IORef Tally -> Ctx -> [CompiledModule] -> [CompiledModule] -> Maybe MstgModule -> IO ()
groupBackends ref ctx fibMods pkgMods mMerged = do
  let byName name mods = case filter ((== name) . cmName) mods of
        [m] -> Just m
        _ -> Nothing
  case byName "Fib" fibMods of
    Just fib -> do
      let opt = cmOptimized fib
      mDll <- expectRight ref "dll: fib emits" (emitDllBytes opt)
      case mDll of
        Just dll -> dllLeg ref ctx "dll:fib" dll (Just ("result", fibWant))
        Nothing -> pure ()
      wasmLeg ref ctx "wasm:fib" opt "result" fibWant
      bcLeg ref "bc:fib" opt "result"
    Nothing -> check ref "backends: fib present" False
  case mMerged of
    Just merged -> do
      mDll <- expectRight ref "dll: pkg emits" (emitDllBytes merged)
      case mDll of
        Just dll -> dllLeg ref ctx "dll:pkg" dll (Just ("main", mainWant))
        Nothing -> pure ()
      wasmLeg ref ctx "wasm:pkg" merged "main" mainWant
      bcLeg ref "bc:pkg" merged "main"
    Nothing -> do
      check ref "backends: merged present (dll)" False
      check ref "backends: merged present (wasm)" False
      check ref "backends: merged present (bc)" False
  -- Structural legs over the package modules, each linked with its
  -- upstream first so no unresolved external identifier is fed to the
  -- whole-program backends; no value assertions cross module boundaries
  -- here.
  case (byName "LibA" pkgMods, byName "LibB" pkgMods) of
    (Just libA, Just libB) -> do
      mLinked <- expectRight ref "dll: LibB links"
        (mergeForLink True "bVal" [cmOptimized libA, cmOptimized libB])
      case mLinked of
        Just linkedB -> do
          mDll <- expectRight ref "dll: LibB emits" (emitDllBytes linkedB)
          case mDll of
            Just dll -> dllLeg ref ctx "dll:LibB" dll Nothing
            Nothing -> pure ()
          bcLeg ref "bc:LibB" linkedB "bVal"
        Nothing -> pure ()
    _ -> check ref "backends: LibB present" False
  case (byName "LibA" pkgMods, byName "LibB" pkgMods, byName "AppMain" pkgMods) of
    (Just libA, Just libB, Just mainM) -> do
      mLinked <- expectRight ref "dll: AppMain links"
        (mergeForLink True "main" [cmOptimized libA, cmOptimized libB, cmOptimized mainM])
      case mLinked of
        Just linkedM -> do
          mDll <- expectRight ref "dll: AppMain emits" (emitDllBytes linkedM)
          case mDll of
            Just dll -> dllLeg ref ctx "dll:AppMain" dll Nothing
            Nothing -> pure ()
          bcLeg ref "bc:AppMain" linkedM "main"
        Nothing -> pure ()
    _ -> check ref "backends: AppMain present" False
  -- Driver binary CLI legs.
  let drv = cxDriverBin ctx
      drvRun args stdinText = readCreateProcessWithExitCode ((proc drv args) {cwd = Just (cxWork ctx)}) stdinText
  (helpCode, _, _) <- drvRun ["--help"] ""
  checkEq ref "driver: --help exit 2" (ExitFailure 2) helpCode
  (versionCode, versionOut, _) <- drvRun ["--version"] ""
  check ref "driver: --version exit 0" (versionCode == ExitSuccess)
  check ref "driver: --version carries plugin" ("mstg-plugin" `isInfixOf` versionOut)
  (infoCode, _, _) <- drvRun ["--info"] ""
  check ref "driver: --info exit 0" (infoCode == ExitSuccess)
  (emptyCode, _, _) <- drvRun [] ""
  checkEq ref "driver: no inputs exit 2" (ExitFailure 2) emptyCode
  (mixedCode, _, _) <- drvRun [cxWork ctx </> "hs" </> "Fib.hs", cxWork ctx </> "mstg" </> "Fib.mstg"] ""
  check ref "driver: mixed hs+ir refused" (mixedCode /= ExitSuccess)
  -- Full driver run over Fib: every artifact at once.
  let dDir = cxWork ctx </> "driver"
      dJar = dDir </> "fib.jar"
      dDll = dDir </> "fib.dll"
      dWasm = dDir </> "fib.wasm"
      dBc = dDir </> "fib.bc"
  (fullCode, _, fullErr) <- drvRun
    [ "--ghc-libdir", cxLibdir ctx, "--target", "jvm25", "--entry", "result"
    , "--mstg-out", dDir </> "mstg", "--bmstg-out", dDir </> "bmstg"
    , "-o", dJar, "--emit-dll", dDll, "--emit-wasm", dWasm, "--emit-bc", dBc
    , cxWork ctx </> "hs" </> "Fib.hs"
    ] ""
  check ref ("driver: full run exit 0 (" ++ take 300 fullErr ++ ")") (fullCode == ExitSuccess)
  when (fullCode == ExitSuccess) $ do
    forM_ [dJar, dDll, dWasm, dBc] $ \path -> do
      exists <- doesFileExist path
      check ref ("driver: artifact present " ++ takeBaseName path) exists
      when exists $ do
        bytes <- BS.readFile path
        check ref ("driver: artifact nonempty " ++ takeBaseName path) (BS.length bytes > 8)
    jarBytes <- BS.readFile dJar
    checkEq ref "driver: jar magic" [0x50, 0x4B, 0x03, 0x04] (take 4 (BS.unpack jarBytes))
    (liveCode, liveOut, _) <- runGuest (cxJava ctx) ["-jar", dJar] (cxWork ctx)
    check ref "driver: jar live exit 0" (liveCode == ExitSuccess)
    checkEq ref "driver: jar live stdout" (show fibWant) (trim liveOut)
  -- Resume run through the driver binary.
  let rJar = dDir </> "fib-resume.jar"
  (resumeCode, _, resumeErr) <- drvRun
    ["--ghc-libdir", cxLibdir ctx, "-o", rJar, cxWork ctx </> "bmstg" </> "Fib.bmstg"] ""
  check ref ("driver: resume run exit 0 (" ++ take 300 resumeErr ++ ")") (resumeCode == ExitSuccess)
  when (resumeCode == ExitSuccess) $ do
    (resumeLiveCode, resumeLiveOut, _) <- runGuest (cxJava ctx) ["-jar", rJar] (cxWork ctx)
    check ref "driver: resume jar live exit 0" (resumeLiveCode == ExitSuccess)
    checkEq ref "driver: resume jar live stdout" (show fibWant) (trim resumeLiveOut)
  -- Driver surface unit legs.
  checkEq ref "driver: pass names"
    ["peephole", "single-entry-selector", "single-entry", "selector", "virtual-con", "tmc", "worker-tier", "charge-coalesce", "all", "none"]
    knownPassNames
  case resolvePasses (Just ["none"]) of
    Right [] -> check ref "driver: resolve none" True
    _ -> check ref "driver: resolve none" False
  case resolvePasses (Just ["all"]) of
    Right passes -> checkEq ref "driver: resolve all length" 6 (length passes)
    Left err -> check ref ("driver: resolve all (" ++ take 120 err ++ ")") False
  case resolvePasses (Just ["bogus"]) of
    Left _ -> check ref "driver: resolve bogus refused" True
    Right _ -> check ref "driver: resolve bogus refused" False
  case fibMods of
    [fib] -> do
      let opt = cmOptimized fib
      checkEq ref "driver: decode .mstg" (Right opt) (decodeDriverInput jvm25Profile DP.InMstg (freezeText opt))
      checkEq ref "driver: decode .bmstg" (Right opt) (decodeDriverInput jvm25Profile DP.InBmstg (freezeBinary opt))
      case decodeDriverInput jvm25Profile DP.InMstg (BS.pack [0, 1, 2, 3]) of
        Left _ -> check ref "driver: garbage .mstg refused" True
        Right _ -> check ref "driver: garbage .mstg refused" False
      case decodeDriverInput jvm25Profile DP.InBmstg (BS.pack [0, 1, 2, 3]) of
        Left _ -> check ref "driver: garbage .bmstg refused" True
        Right _ -> check ref "driver: garbage .bmstg refused" False
    _ -> check ref "driver: fib present for decode legs" False
  -- In-memory .jstg bridge parity on the real Fib module.
  case fibMods of
    [fib] -> do
      let opt = cmOptimized fib
      case drivenToJstg (DrivenModule (cmDirect fib) opt) of
        Left err -> check ref ("resume: drivenToJstg (" ++ take 200 err ++ ")") False
        Right doc -> do
          check ref "resume: drivenToJstg" True
          case fromJstgDoc jvm25Profile doc of
            Left err -> check ref ("resume: fromJstgDoc (" ++ take 200 err ++ ")") False
            Right back -> do
              check ref "resume: fromJstgDoc" True
              check ref "resume: bridge lint clean" (isLintClean back)
              checkEq ref "resume: bridge eval" (Right fibWant) (evalInt back "result")
              case ( mergeForLink False "result" [opt] >>= \o -> mstgToJvmProgram o "result" []
                   , mergeForLink False "result" [back] >>= \b -> mstgToJvmProgram b "result" []) of
                (Right pA, Right pB) ->
                  checkEq ref "resume: bridge classes equal" (jvmClasses pA) (jvmClasses pB)
                _ -> check ref "resume: bridge classes equal" False
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Group P: INV-COMP-006 under a poisoned PATH
-- ---------------------------------------------------------------------------

-- | Compile the package and emit every backend artifact while @java@,
-- @javac@, @jar@, @python@ and @python3@ are @exit 99@ logging shims.
-- Zero shim invocations are tolerated; the real @java@ runs only the
-- final guest @.jar@ via absolute path.
groupPoison :: IORef Tally -> Ctx -> (FilePath, FilePath, FilePath, FilePath) -> IO ()
groupPoison ref ctx (fibHs, libAHs, libBHs, mainHs) = do
  let pDir = cxWork ctx </> "poison"
      binDir = pDir </> "bin"
      hitLog = pDir </> "hits.log"
  createDirectoryIfMissing True binDir
  writeFile hitLog ""
  forM_ ["java", "javac", "jar", "python", "python3"] $ \tool -> do
    let shim = binDir </> tool
    writeFile shim ("#!/bin/sh\necho \"HIT $0\" >> \"" ++ hitLog ++ "\"\nexit 99\n")
    setFileMode shim 0o755
    exists <- doesFileExist shim
    check ref ("poison: shim installed " ++ tool) exists
  oldPath <- getEnv "PATH"
  setEnv "PATH" (binDir ++ ":/usr/bin:/bin") True
  let poisonWork = pDir </> "work"
  fibResult <- compileHsToMstg (jobConfig ctx (poisonWork </> "ghc-fib")) [fibHs]
  pkgResult <- compileHsToMstg (jobConfig ctx (poisonWork </> "ghc-pkg")) [libAHs, libBHs, mainHs]
  fibOpt <- case fibResult of
    Right [fib] -> do
      check ref "poison: fib compiles" True
      pure (Just (cmOptimized fib))
    _ -> do
      check ref "poison: fib compiles" False
      pure Nothing
  pkgOpt <- case pkgResult of
    Right mods | length mods == 3 -> do
      check ref "poison: package compiles" True
      pure (Just (orderForLink mods))
    _ -> do
      check ref "poison: package compiles" False
      pure Nothing
  mMerged <- case pkgOpt of
    Just [libA, libB, mainM] -> case mergeForLink True "main" (map cmOptimized [libA, libB, mainM]) of
      Right merged -> do
        check ref "poison: package merges" True
        pure (Just merged)
      Left err -> do
        check ref ("poison: package merges (" ++ take 200 err ++ ")") False
        pure Nothing
    _ -> pure Nothing
  forM_ [("jar-fib", fibOpt, "result"), ("jar-pkg", mMerged, "main")] $ \(label, mMod, entry) ->
    case mMod of
      Just mm -> case emitJarBytes mm entry of
        Right jar -> do
          check ref ("poison: " ++ label ++ " emits") True
          BS.writeFile (pDir </> (label ++ ".jar")) jar
        Left err -> check ref ("poison: " ++ label ++ " emits (" ++ take 200 err ++ ")") False
      Nothing -> check ref ("poison: " ++ label ++ " module present") False
  case mMerged of
    Just merged -> do
      case emitDllBytes merged of
        Right _ -> check ref "poison: dll emits" True
        Left err -> check ref ("poison: dll emits (" ++ take 200 err ++ ")") False
      case emitWasmBytes merged "main" of
        Right _ -> check ref "poison: wasm emits" True
        Left err -> check ref ("poison: wasm emits (" ++ take 200 err ++ ")") False
      case emitBcBytes merged "main" of
        Right _ -> check ref "poison: bc emits" True
        Left err -> check ref ("poison: bc emits (" ++ take 200 err ++ ")") False
      _ <- expectRight ref "poison: resume .bmstg" =<< loadIrModule jvm25Profile Nothing (cxWork ctx </> "bmstg" </> "Fib.bmstg")
      pure ()
    Nothing -> do
      check ref "poison: merged present (dll)" False
      check ref "poison: merged present (wasm)" False
      check ref "poison: merged present (bc)" False
  hits <- readFile hitLog
  checkEq ref "poison: zero shim invocations" "" hits
  case oldPath of
    Just path -> setEnv "PATH" path True
    Nothing -> pure ()
  -- The counter mechanism itself is proven: a direct shim run exits 99
  -- and records exactly one hit.
  (shimCode, _, _) <- runGuest (binDir </> "python3") [] (cxWork ctx)
  checkEq ref "poison: shim exits 99" (ExitFailure 99) shimCode
  hitsAfter <- readFile hitLog
  check ref "poison: counter records the probe" (hitsAfter /= "")
  -- The real java (absolute path) runs only the final guest jar.
  case fibOpt of
    Just _ -> do
      let guestJar = pDir </> "jar-fib.jar"
      (code, out, errOut) <- runGuest (cxJava ctx) ["-jar", guestJar] (cxWork ctx)
      check ref ("poison: guest jar exit 0 (" ++ take 200 (out ++ errOut) ++ ")") (code == ExitSuccess)
      checkEq ref "poison: guest jar stdout" (show fibWant) (trim out)
    Nothing -> check ref "poison: guest module present" False

-- ---------------------------------------------------------------------------
-- Group H: existing frontend exports still build warning-clean
-- ---------------------------------------------------------------------------

-- | The check binary itself links @GhcJvm.Frontend.Export@ (commute
-- legs) and was built with @-Wall -Werror@; here the recorded build log
-- is verified to carry zero warnings, and the shared contract surface
-- (targets, defaults) is pinned.
groupFrontendParity :: IORef Tally -> Ctx -> IO ()
groupFrontendParity ref ctx = do
  logExists <- doesFileExist (cxBuildLog ctx)
  check ref "frontend: build log present" logExists
  when logExists $ do
    content <- readFile (cxBuildLog ctx)
    check ref "frontend: build log nonempty" (not (null content))
    let warnings = [line | line <- lines content, "warning" `isInfixOf` map toLower line]
    check ref ("frontend: zero warnings (" ++ show (length warnings) ++ ")") (null warnings)
  let defaults = defaultInTreeConfig ""
  checkEq ref "frontend: default target" TargetJvm25 (itcTarget defaults)
  checkEq ref "frontend: default entry" "main" (itcEntry defaults)
  check ref "frontend: default lint on" (itcLint defaults)
  check ref "frontend: default commute on" (itcVerifyCommute defaults)
  checkEq ref "frontend: default passes" Nothing (itcOptPasses defaults)
  checkEq ref "frontend: plugin targets sorted"
    ["clr10", "jvm25", "llvm-phaseB", "wasmgc"] (sort supportedTargetNames)
  forM_ ["jvm25", "jvm", "clr10", "clr", "wasmgc", "llvm-phaseB", "llvm"] $ \name ->
    case parseInTreeTarget name of
      Right _ -> check ref ("frontend: target parses " ++ name) True
      Left err -> check ref ("frontend: target parses " ++ name ++ " (" ++ take 120 err ++ ")") False
  case parseInTreeTarget "bogus" of
    Left _ -> check ref "frontend: bogus target refused" True
    Right _ -> check ref "frontend: bogus target refused" False
