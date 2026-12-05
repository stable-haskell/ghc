-- SPDX-License-Identifier: Apache-2.0
-- | B3 performance-slice check for the in-process native frontend and
-- JSTG validators (@perf:compiler-self-perf@, batch 132).
--
-- Covers the owned slice:
-- @NativeHsCpp@, @NativeUnlit@, @HsCppCacheKey@, @FrontendExecBinding@,
-- @FrontendLinkerSupport@, @FrontendProducer@, @FrontendWrapperSupport@,
-- @BinderValidate@, @BoundedInput@, @CanonicalValidate@, @CaseValidate@,
-- @Composer@, @ExprValidate@, @ExternalValidate@, @FeatureValidate@.
--
-- Every leg pins behavior that the O(N log N) linearization
-- (See Note [B3 JSTG Frontend Perf] in 'NativeUnlit') must preserve:
-- byte-identical preprocessing\/unlitter output, identical
-- SHA-256\/cache-key digests, identical validator verdict classes, and
-- every negative-corpus refusal shape mirrored from
-- @native-hs\/frontend-tools\/corpus@ (@neg-*@) and
-- @native-hs\/jstg\/fixtures@ (@neg-*@).  Timing legs print @TIMING@
-- lines (wall-clock milliseconds, excluded from determinism
-- comparison); every other line is byte-deterministic across runs.
--
-- Build with the pinned GHC 9.14 (zero new flags, INV-QUAL-006):
-- @ghc --make -O1 -Wall -Werror -Wincomplete-patterns@ with
-- @-package base -package bytestring -package text -package directory@
-- @-package filepath -package unix -package time@ and
-- @-inative-hs\/jstg -inative-hs\/frontend-tools@.
module Main (main) where

import BinderValidate (validateBinders)
import BoundedInput (BoundedInput (..), InputFailure (..), readBoundedInput)
import CanonicalValidate (validateCanonical)
import CaseValidate (validateAltCon, validateAltType, validateCase)
import Composer (validateComposedJson)
import Control.Exception (SomeException, try)
import Data.Char (isHexDigit)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf)
import qualified Data.ByteString as BS
import ExprValidate
  ( validateArg
  , validateExpr
  , validateIdentity
  , validateLit
  , validateLocalBinder
  , validateOp
  )
import ExternalValidate (validateExternals)
import FeatureValidate (validateFeatures)
import FrontendExecBinding (ChainStep (..), chainStep)
import FrontendLinkerSupport (linkerSupportExecutables, linkerSupportFiles)
import FrontendProducer (emitFrontendProducerSeeds)
import FrontendWrapperSupport
  ( maxWrapperBytes
  , supportPathBound
  , wrapperSupportExecutables
  , wrapperSupportFiles
  )
import HsCppCacheKey (CppKeyEnv (..), cppCacheKey, sha256Hex)
import Jstg.Json (JVal (..), parseJson)
import NativeHsCpp (CppConfig (..), CppFlag (..), cppPreprocess, defaultCppConfig)
import NativeUnlit (UnlitError (..), unlit)
import System.CPUTime (getCPUTime)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..))

-- ---------------------------------------------------------------------------
-- Harness.
-- ---------------------------------------------------------------------------

-- | Mutable (pass, fail, refusals) counters.
type Counts = (Int, Int, Int)

newCounts :: IO (IORef Counts)
newCounts = newIORef (0, 0, 0)

-- | Run one leg: print @PASS@\/@FAIL@, bump counters.  Refusal legs
-- count toward @refusals@ when they pass.
runLeg :: IORef Counts -> String -> Bool -> IO Bool -> IO ()
runLeg ref name isRefusal action = do
  result <- try action :: IO (Either SomeException Bool)
  case result of
    Right True -> do
      putStrLn ("PASS " ++ name)
      modifyIORef' ref (\(p, f, r) -> (p + 1, f, if isRefusal then r + 1 else r))
    _ -> do
      putStrLn ("FAIL " ++ name)
      modifyIORef' ref (\(p, f, r) -> (p, f + 1, r))

-- | A pure boolean leg.
boolLeg :: IORef Counts -> String -> Bool -> Bool -> IO ()
boolLeg ref name isRefusal ok = runLeg ref name isRefusal (pure ok)

isPass :: Verdict -> Bool
isPass Pass = True
isPass _ = False

isFail :: Verdict -> Bool
isFail (Fail _) = True
isFail _ = False

failPrefix :: String -> Verdict -> Bool
failPrefix prefix (Fail message) = prefix `isInfixOf` message
failPrefix _ _ = False

-- | Time an IO action in whole milliseconds for @TIMING@ legs.
timedMs :: IO a -> IO (a, Integer)
timedMs action = do
  start <- getCPUTime
  result <- action
  end <- getCPUTime
  pure (result, (end - start) `div` 1000000000)

timingLeg :: IORef Counts -> String -> IO Bool -> IO ()
timingLeg ref name action = do
  (ok, ms) <- timedMs action
  putStrLn ("TIMING " ++ name ++ " " ++ show ms ++ "ms")
  runLeg ref name False (pure ok)

-- ---------------------------------------------------------------------------
-- NativeUnlit legs.
-- ---------------------------------------------------------------------------

unlitLegs :: IORef Counts -> IO ()
unlitLegs ref = do
  boolLeg ref "unlit-bird-keeps-code" False
    (unlit "> a\nplain\n> b\n" == Right "a\n\nb\n")
  boolLeg ref "unlit-bird-strips-one-space" False
    (unlit "> code\n" == Right "code\n")
  boolLeg ref "unlit-bird-keeps-nospace" False
    (unlit ">code\n" == Right "code\n")
  boolLeg ref "unlit-latex-keeps-block" False
    (unlit "\\begin{code}\nX\n\\end{code}\n" == Right "\nX\n\n")
  boolLeg ref "unlit-latex-blank-outside" False
    (unlit "\\begin{code}\n\\end{code}\nfoo\n" == Right "\n\n\n")
  boolLeg ref "unlit-plain-becomes-blank" False
    (unlit "plain\n" == Right "\n")
  boolLeg ref "unlit-crlf-normalized" False
    (unlit "> a\r\n" == Right "a\n")
  -- Negative-corpus refusals (mirroring the .lhs negative shapes).
  boolLeg ref "unlit-mixed-refuses" True
    (unlit "> a\n\\begin{code}\n" == Left (MixedBlocks 1))
  boolLeg ref "unlit-unterminated-refuses" True
    (unlit "\\begin{code}\nX\n" == Left (UnterminatedBegin 1))
  boolLeg ref "unlit-stray-end-refuses" True
    (unlit "\\begin{code}\nX\n\\end{code}\n\\end{code}\n" == Left (StrayEnd 4))
  boolLeg ref "unlit-nested-refuses" True
    (unlit "\\begin{code}\n\\begin{code}\n\\end{code}\n\\end{code}\n"
      == Left (NestedBegin 2))
  -- Line-count preservation on generated input (linear shape probe).
  boolLeg ref "unlit-line-count-holds" False
    (let big = concatMap (\i -> "> line" ++ show i ++ "\n") [1 .. 500 :: Int]
     in case unlit big of
       Right out -> length (lines out) == length (lines big)
       Left _ -> False)
  timingLeg ref "unlit-scale-20k" $ do
    let big = concatMap (\i -> "> line" ++ show i ++ "\n") [1 .. 20000 :: Int]
    case unlit big of
      Right out -> pure (length (lines out) == length (lines big))
      Left _ -> pure False

-- ---------------------------------------------------------------------------
-- NativeHsCpp legs.
-- ---------------------------------------------------------------------------

cppConfig :: CppConfig
cppConfig = defaultCppConfig

-- | Run the preprocessor on an in-memory source (no includes).
runCpp :: String -> IO (Either String String)
runCpp source = do
  result <- cppPreprocess cppConfig "b3-test.hs" source
  pure (either (Left . show) Right result)

cppLegs :: IORef Counts -> IO ()
cppLegs ref = do
  -- Positive: object and function macros, conditionals, defined.
  runLeg ref "cpp-object-macro" False $ do
    out <- runCpp "#define X 42\nint x = X;\n"
    pure (out == Right (prologue ++ "\n\nint x = 42;\n\n"))
  runLeg ref "cpp-function-macro" False $ do
    out <- runCpp "#define F(a) a+1\nint y = F(4);\n"
    pure (either (const False) ("int y = 4 +1;" `isInfixOf`) out)
  runLeg ref "cpp-ifdef-taken" False $ do
    out <- runCpp "#define A 1\n#ifdef A\nkept\n#endif\n"
    pure (either (const False) ("kept" `isInfixOf`) out)
  runLeg ref "cpp-ifndef-skipped" False $ do
    out <- runCpp "#define A 1\n#ifndef A\ngone\n#else\nhere\n#endif\n"
    pure (either (const False) (\s -> "here" `isInfixOf` s && not ("gone" `isInfixOf` s)) out)
  runLeg ref "cpp-if-expr" False $ do
    out <- runCpp "#if 1+2*3 == 7\nseven\n#endif\n"
    pure (either (const False) ("seven" `isInfixOf`) out)
  runLeg ref "cpp-defined-op" False $ do
    out <- runCpp "#define A 1\n#if defined(A) && !defined(B)\nyes\n#endif\n"
    pure (either (const False) ("yes" `isInfixOf`) out)
  runLeg ref "cpp-undef" False $ do
    out <- runCpp "#define A 1\n#undef A\n#ifdef A\ngone\n#endif\ndone\n"
    pure (either (const False) (\s -> "done" `isInfixOf` s && not ("gone" `isInfixOf` s)) out)
  runLeg ref "cpp-line-count" False $ do
    out <- runCpp "a\nb\n"
    pure (either (const False) (\s -> length (lines s) == 10 + 3) out)
  runLeg ref "cpp-dash-D-flag" False $ do
    result <- cppPreprocess cppConfig { cppFlags = [CppDefine "W=7"] } "b3-test.hs" "#if W == 7\nseven\n#endif\n"
    pure (either (const False) ("seven" `isInfixOf`) result)
  runLeg ref "cpp-dash-U-flag" False $ do
    result <- cppPreprocess cppConfig { cppFlags = [CppDefine "A=1", CppUndef "A"] } "b3-test.hs" "#ifdef A\ngone\n#endif\ndone\n"
    pure (either (const False) (\s -> "done" `isInfixOf` s && not ("gone" `isInfixOf` s)) result)
  -- Negative-corpus refusals (mirroring corpus/neg-* shapes).
  runLeg ref "cpp-error-directive-refuses" True $ do
    out <- runCpp "#error boom\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-divzero-refuses" True $ do
    out <- runCpp "#if 1/0\nx\n#endif\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-modzero-refuses" True $ do
    out <- runCpp "#if 1%0\nx\n#endif\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-float-if-refuses" True $ do
    out <- runCpp "#if 1.5\nx\n#endif\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-bad-directive-refuses" True $ do
    out <- runCpp "#bogus directive here\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-else-noif-refuses" True $ do
    out <- runCpp "#else\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-endif-noif-refuses" True $ do
    out <- runCpp "#endif\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-unterminated-if-refuses" True $ do
    out <- runCpp "#if 1\nx\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-unterminated-comment-refuses" True $ do
    out <- runCpp "int x = 1; /* never ends\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-arity-refuses" True $ do
    out <- runCpp "#define F(a) a\nF(1,2)\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-missing-include-refuses" True $ do
    out <- runCpp "#include \"definitely-missing-b3.h\"\n"
    pure (either (const True) (const False) out)
  runLeg ref "cpp-string-in-if-refuses" True $ do
    out <- runCpp "#if \"x\"\n1\n#endif\n"
    pure (either (const True) (const False) out)
  timingLeg ref "cpp-scale-defines" $ do
    let defs = concatMap (\i -> "#define M" ++ show i ++ " " ++ show i ++ "\n") [1 .. 1500 :: Int]
        uses = concatMap (\i -> "int v" ++ show i ++ " = M" ++ show i ++ ";\n") [1 .. 1500 :: Int]
    out <- runCpp (defs ++ uses)
    pure (either (const False) (\s -> "int v1500 = 1500;" `isInfixOf` s) out)

-- | The fixed 10-line prologue for @b3-test.hs@ with 4 built-in blanks.
prologue :: String
prologue =
  "# 1 \"b3-test.hs\"\n# 1 \"<built-in>\" 1\n# 1 \"<built-in>\" 3\n\n\n\n\n"
    ++ "# 1 \"<command line>\" 1\n# 1 \"<built-in>\" 2\n# 1 \"b3-test.hs\" 2"

-- ---------------------------------------------------------------------------
-- HsCppCacheKey legs.
-- ---------------------------------------------------------------------------

testEnv :: CppKeyEnv
testEnv = CppKeyEnv
  { keyDefines = [("A", "1"), ("B", "x")]
  , keyUndefs = ["C"]
  , keyIncDirs = ["/nix/store/inc"]
  , keySource = BS.pack (map (fromIntegral . fromEnum) ("int x = 1;\n" :: String))
  , keyHeaders = [("/nix/store/h.h", BS.pack [104])]
  }

cacheKeyLegs :: IORef Counts -> IO ()
cacheKeyLegs ref = do
  boolLeg ref "sha256-abc-vector" False
    (sha256Hex (BS.pack [97, 98, 99])
      == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  boolLeg ref "sha256-empty-vector" False
    (sha256Hex BS.empty
      == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
  boolLeg ref "cachekey-64-lower-hex" False
    (let key = cppCacheKey testEnv
     in length key == 64 && all isHexDigit key)
  boolLeg ref "cachekey-deterministic" False
    (cppCacheKey testEnv == cppCacheKey testEnv)
  boolLeg ref "cachekey-source-sensitive" False
    (cppCacheKey testEnv /= cppCacheKey testEnv
      { keySource = BS.pack [0] })
  boolLeg ref "cachekey-define-sensitive" False
    (cppCacheKey testEnv /= cppCacheKey testEnv
      { keyDefines = [("A", "2"), ("B", "x")] })
  boolLeg ref "cachekey-define-order-insensitive" False
    (cppCacheKey testEnv == cppCacheKey testEnv
      { keyDefines = [("B", "x"), ("A", "1")] })
  boolLeg ref "cachekey-header-sensitive" False
    (cppCacheKey testEnv /= cppCacheKey testEnv
      { keyHeaders = [("/nix/store/h.h", BS.pack [105])] })
  timingLeg ref "sha256-scale-1mib" $ do
    let big = BS.replicate 1048576 97
    pure (length (sha256Hex big) == 64)

-- ---------------------------------------------------------------------------
-- FrontendExecBinding legs.
-- ---------------------------------------------------------------------------

execBindingLegs :: IORef Counts -> IO ()
execBindingLegs ref = do
  boolLeg ref "exec-bare-binary" False
    (chainStep "int main() {}\n" == Right ChainBinary)
  boolLeg ref "exec-empty-binary" False
    (chainStep "" == Right ChainBinary)
  boolLeg ref "exec-hash-only-binary" False
    (chainStep "#\n" == Right ChainBinary)
  boolLeg ref "exec-absolute-interp" False
    (chainStep "#!/bin/sh\n" == Right (ChainNext "/bin/sh"))
  boolLeg ref "exec-interp-extra-args" False
    (chainStep "#!/bin/sh -e\n" == Right (ChainNext "/bin/sh"))
  boolLeg ref "exec-crlf-stripped" False
    (chainStep "#!/bin/sh\r\n" == Right (ChainNext "/bin/sh"))
  boolLeg ref "exec-env-payload" False
    (chainStep "#!/usr/bin/env python3\n" == Right (ChainEnvPayload "python3"))
  boolLeg ref "exec-later-lines-ignored" False
    (chainStep "#!/bin/sh\n#!/evil\n" == Right (ChainNext "/bin/sh"))
  boolLeg ref "exec-empty-shebang-refuses" True
    (chainStep "#!\n" == Left "empty shebang line")
  boolLeg ref "exec-env-no-payload-refuses" True
    (chainStep "#!/usr/bin/env\n" == Left "env shebang without payload")
  boolLeg ref "exec-relative-refuses" True
    (chainStep "#!relative/tool\n" == Left "non-absolute script interpreter: relative/tool")

-- ---------------------------------------------------------------------------
-- FrontendProducer legs.
-- ---------------------------------------------------------------------------

shaA :: String
shaA = replicate 64 'a'

rootA :: String
rootA = "/nix/store/" ++ replicate 32 'a' ++ "-coreutils-9.1"

rootB :: String
rootB = "/nix/store/" ++ replicate 32 'b' ++ "-gmp-6.3.0"

producerLegs :: IORef Counts -> IO ()
producerLegs ref = do
  boolLeg ref "producer-good-record" False
    (emitFrontendProducerSeeds shaA [rootA, rootB]
      == Right ("frontend " ++ shaA ++ "\n" ++ rootA ++ "\n" ++ rootB ++ "\n"))
  boolLeg ref "producer-short-sha-refuses" True
    (either (const True) (const False) (emitFrontendProducerSeeds (take 63 shaA) [rootA]))
  boolLeg ref "producer-uppercase-sha-refuses" True
    (either (const True) (const False) (emitFrontendProducerSeeds (replicate 64 'A') [rootA]))
  boolLeg ref "producer-zero-roots-refuses" True
    (either (const True) (const False) (emitFrontendProducerSeeds shaA []))
  boolLeg ref "producer-dup-roots-refuses" True
    (either (const True) (const False) (emitFrontendProducerSeeds shaA [rootA, rootA]))
  boolLeg ref "producer-nonstore-refuses" True
    (either (const True) (const False) (emitFrontendProducerSeeds shaA ["/etc/passwd"]))
  boolLeg ref "producer-relative-refuses" True
    (either (const True) (const False) (emitFrontendProducerSeeds shaA ["nix/store/" ++ drop 11 rootA]))
  boolLeg ref "producer-whitespace-refuses" True
    (either (const True) (const False) (emitFrontendProducerSeeds shaA [rootA ++ " "]))
  boolLeg ref "producer-doubleslash-refuses" True
    (either (const True) (const False) (emitFrontendProducerSeeds shaA ["/nix/store//" ++ drop 11 rootA]))
  boolLeg ref "producer-65-roots-refuse" True
    (either (const True) (const False)
      (emitFrontendProducerSeeds shaA (take 65 (cycle [rootA, rootB]))))
  timingLeg ref "producer-scale-64-roots" $
    pure (either (const False) (const True)
      (emitFrontendProducerSeeds shaA
        ["/nix/store/" ++ replicate 32 'a' ++ "-n" ++ show i | i <- [1 .. 64 :: Int]]))

-- ---------------------------------------------------------------------------
-- FrontendWrapperSupport / FrontendLinkerSupport legs.
-- ---------------------------------------------------------------------------

coreA :: String
coreA = "/nix/store/" ++ replicate 32 'a' ++ "-coreutils-9.1"

clangB :: String
clangB = "/nix/store/" ++ replicate 32 'b' ++ "-clang-21"

utilsC :: String
utilsC = "/nix/store/" ++ replicate 32 'c' ++ "-xutils-1.0"

ldD :: String
ldD = "/nix/store/" ++ replicate 32 'd' ++ "-ld-2.44"

mktempA, rmA, compilerB, expandC :: String
mktempA = coreA </> "bin/mktemp"
rmA = coreA </> "bin/rm"
compilerB = clangB </> "bin/clang"
expandC = utilsC </> "bin/expand-response-params"

-- | The mktemp line template shared by the wrapper legs.
mktempLine :: String -> String -> String
mktempLine tool template =
  "responseFile=$(" ++ tool ++ " \"${TMPDIR:-/tmp}/" ++ template ++ "\")"

wrapperGood :: String
wrapperGood = unlines
  [ mktempLine mktempA "cc-params.XXXXXX"
  , "trap '" ++ rmA ++ " -f -- \"$responseFile\"' EXIT"
  , compilerB ++ " \"@$responseFile\""
  , "exec " ++ compilerB ++ " \\"
  ]

utilsGood :: String
utilsGood = unlines
  [ "readarray -d '' params < <(\"" ++ expandC ++ "\" \"$@\")"
  ]

ldGood :: String
ldGood = unlines
  [ mktempLine mktempA "ld-params.XXXXXX"
  , "trap '" ++ rmA ++ " -f -- \"$responseFile\"' EXIT"
  , "PATH=\"" ++ (coreA </> "bin") ++ "\""
  , "if dir2=$(realpath -s \"$dir\"); then"
  , "if dir2=$(realpath -s \"$dir\"); then"
  , (ldD </> "bin/ld") ++ " \"@$responseFile\""
  , (ldD </> "bin/ld") ++ " \\"
  ]

wrapperLegs :: IORef Counts -> IO ()
wrapperLegs ref = do
  let wrapper = clangB </> "bin/clang"
      roots = [coreA, clangB, utilsC]
  boolLeg ref "wrapper-files-good" False
    (wrapperSupportFiles roots wrapper
      == Right (clangB </> "nix-support/orig-cc", clangB </> "nix-support/utils.bash"))
  boolLeg ref "wrapper-execs-good" False
    (wrapperSupportExecutables roots wrapper clangB wrapperGood utilsGood
      == Right [mktempA, rmA, compilerB, expandC])
  boolLeg ref "wrapper-nonstore-refuses" True
    (either (const True) (const False)
      (wrapperSupportExecutables ["/etc"] "/etc/clang" "x" wrapperGood utilsGood))
  boolLeg ref "wrapper-double-mktemp-refuses" True
    (either ("must appear exactly once" `isInfixOf`) (const False)
      (wrapperSupportExecutables roots wrapper clangB
        (mktempLine mktempA "cc-params.XXXXXX" ++ "\n" ++ wrapperGood) utilsGood))
  boolLeg ref "wrapper-bad-fallback-refuses" True
    (either ("unsupported shape" `isInfixOf`) (const False)
      (wrapperSupportExecutables roots wrapper clangB
        (unlines
          [ mktempLine mktempA "cc-params.XXXXXX"
          , "trap '" ++ rmA ++ " -f -- \"$responseFile\"' EXIT"
          , compilerB ++ " \"@$responseFile\""
          , "exec " ++ compilerB
          ]) utilsGood))
  boolLeg ref "wrapper-origcc-two-lines-refuses" True
    (either ("orig-cc" `isInfixOf`) (const False)
      (wrapperSupportExecutables roots wrapper (clangB ++ "\n" ++ clangB) wrapperGood utilsGood))
  boolLeg ref "wrapper-toolroot-mismatch-refuses" True
    (either ("paired coreutils" `isInfixOf`) (const False)
      (wrapperSupportExecutables roots wrapper clangB
        (unlines
          [ mktempLine (utilsC </> "bin/mktemp") "cc-params.XXXXXX"
          , "trap '" ++ rmA ++ " -f -- \"$responseFile\"' EXIT"
          , compilerB ++ " \"@$responseFile\""
          , "exec " ++ compilerB ++ " \\"
          ]) utilsGood))
  boolLeg ref "wrapper-oversize-refuses" True
    (either ("exceeds its bound" `isInfixOf`) (const False)
      (wrapperSupportExecutables roots wrapper clangB (replicate (maxWrapperBytes + 1) 'x') utilsGood))
  boolLeg ref "wrapper-path-bound-yes" False
    (supportPathBound roots mktempA)
  boolLeg ref "wrapper-path-bound-no" False
    (not (supportPathBound roots "/etc/mktemp"))
  -- Linker wrapper legs.
  let ldWrapper = ldD </> "bin/ld"
      ldRoots = [coreA, ldD, utilsC]
      linkerB = ldD </> "bin/ld"
  boolLeg ref "linker-files-good" False
    (linkerSupportFiles ldRoots ldWrapper
      == Right (ldWrapper, ldD </> "nix-support/utils.bash"))
  boolLeg ref "linker-execs-good" False
    (linkerSupportExecutables ldRoots ldWrapper ldGood utilsGood
      == Right [mktempA, rmA, coreA </> "bin/realpath", linkerB, expandC])
  boolLeg ref "linker-nonstore-refuses" True
    (either (const True) (const False)
      (linkerSupportExecutables ldRoots "/etc/ld" ldGood utilsGood))
  boolLeg ref "linker-triple-rpath-refuses" True
    (either ("exactly twice" `isInfixOf`) (const False)
      (linkerSupportExecutables ldRoots ldWrapper (ldGood ++ "if dir2=$(realpath -s \"$dir\"); then\n") utilsGood))
  boolLeg ref "linker-pin-mismatch-refuses" True
    (either ("paired coreutils bin" `isInfixOf`) (const False)
      (linkerSupportExecutables ldRoots ldWrapper
        (unlines
          [ mktempLine mktempA "ld-params.XXXXXX"
          , "trap '" ++ rmA ++ " -f -- \"$responseFile\"' EXIT"
          , "PATH=\"" ++ (utilsC </> "bin") ++ "\""
          , "if dir2=$(realpath -s \"$dir\"); then"
          , "if dir2=$(realpath -s \"$dir\"); then"
          , (ldD </> "bin/ld") ++ " \"@$responseFile\""
          , (ldD </> "bin/ld") ++ " \\"
          ]) utilsGood))
  boolLeg ref "linker-fallback-disagree-refuses" True
    (either ("disagree" `isInfixOf`) (const False)
      (linkerSupportExecutables ldRoots ldWrapper
        (unlines
          [ mktempLine mktempA "ld-params.XXXXXX"
          , "trap '" ++ rmA ++ " -f -- \"$responseFile\"' EXIT"
          , "PATH=\"" ++ (coreA </> "bin") ++ "\""
          , "if dir2=$(realpath -s \"$dir\"); then"
          , "if dir2=$(realpath -s \"$dir\"); then"
          , linkerB ++ " \"@$responseFile\""
          , (ldD </> "bin/ld.bak") ++ " \\"
          ]) utilsGood))

-- ---------------------------------------------------------------------------
-- BoundedInput legs.
-- ---------------------------------------------------------------------------

boundedInputLegs :: IORef Counts -> IO ()
boundedInputLegs ref = do
  tmp <- getTemporaryDirectory
  let smallPath = tmp </> "b3-bounded-small.txt"
      bigPath = tmp </> "b3-bounded-big.txt"
      badPath = tmp </> "b3-bounded-bad.txt"
  writeFile smallPath "hello\n"
  writeFile bigPath (replicate 100 'x')
  BS.writeFile badPath (BS.pack [0xff, 0xfe, 0x61])
  runLeg ref "bounded-small-ok" False $ do
    result <- readBoundedInput 64 smallPath
    pure (case result of
      Right input -> rawBytes input == BS.pack [104, 101, 108, 108, 111, 10]
        && decodedText input == "hello\n" && byteCount input == 6
      Left _ -> False)
  runLeg ref "bounded-cap-zero-empty" False $ do
    writeFile smallPath ""
    result <- readBoundedInput 0 smallPath
    writeFile smallPath "hello\n"
    pure (case result of
      Right input -> byteCount input == 0
      Left _ -> False)
  runLeg ref "bounded-too-large-refuses" True $ do
    result <- readBoundedInput 10 bigPath
    pure (case result of
      Left (InputTooLarge _ _ _) -> True
      _ -> False)
  runLeg ref "bounded-invalid-cap-refuses" True $ do
    result <- readBoundedInput (-1) smallPath
    pure (case result of
      Left (InvalidCap _) -> True
      _ -> False)
  runLeg ref "bounded-missing-refuses" True $ do
    result <- readBoundedInput 64 (tmp </> "b3-bounded-absent.txt")
    pure (case result of
      Left (InputIOFailure _ _) -> True
      _ -> False)
  runLeg ref "bounded-bad-utf8-refuses" True $ do
    result <- readBoundedInput 64 badPath
    pure (case result of
      Left (InputUtf8Failure _ _) -> True
      _ -> False)
  mapM_ removeFile [smallPath, bigPath, badPath]

-- ---------------------------------------------------------------------------
-- CanonicalValidate legs.
-- ---------------------------------------------------------------------------

canonicalLegs :: IORef Counts -> IO ()
canonicalLegs ref = do
  boolLeg ref "canonical-object-pass" False
    (isPass (validateCanonical "{\"a\":1}"))
  boolLeg ref "canonical-bool-pass" False
    (isPass (validateCanonical "{\"a\":true}"))
  boolLeg ref "canonical-array-pass" False
    (isPass (validateCanonical "[1,2]"))
  boolLeg ref "canonical-empty-pass" False
    (isPass (validateCanonical "[]"))
  boolLeg ref "canonical-whitespace-fails" True
    (failPrefix "V1.1:" (validateCanonical "{\"a\": 1}"))
  boolLeg ref "canonical-unsorted-fails" True
    (isFail (validateCanonical "{\"b\":1,\"a\":2}"))
  boolLeg ref "canonical-trailing-newline-fails" True
    (isFail (validateCanonical "{\"a\":1}\n"))
  boolLeg ref "canonical-leading-space-fails" True
    (isFail (validateCanonical " {\"a\":1}"))
  boolLeg ref "canonical-null-fails" True
    (isFail (validateCanonical "{\"a\":null}"))
  boolLeg ref "canonical-leading-zero-fails" True
    (isFail (validateCanonical "{\"a\":01}"))
  timingLeg ref "canonical-scale-wide-array" $
    pure (isPass (validateCanonical
      ("[" ++ intercalate "," (map show [0 .. 2000 :: Int]) ++ "]")))

-- ---------------------------------------------------------------------------
-- CaseValidate legs.
-- ---------------------------------------------------------------------------

caseLegs :: IORef Counts -> IO ()
caseLegs ref = do
  boolLeg ref "altcon-default-pass" False
    (validateAltCon (JObj [("c", JStr "default")]) == Pass)
  boolLeg ref "altcon-data-pass" False
    (validateAltCon (JObj
      [ ("c", JStr "data")
      , ("con", JObj
          [ ("entity", JStr "constructor")
          , ("module", JStr "M")
          , ("name", JStr "C")
          , ("ns", JStr "d")
          , ("unit", JStr "main")
          ])]) == Pass)
  boolLeg ref "altcon-unknown-fails" True
    (isFail (validateAltCon (JObj [("c", JStr "weird")])))
  boolLeg ref "alttype-poly-pass" False
    (validateAltType (JObj [("t", JStr "poly")]) == Pass)
  boolLeg ref "alttype-prim-pass" False
    (validateAltType (JObj [("rep", JStr "int"), ("t", JStr "prim")]) == Pass)
  boolLeg ref "alttype-unknown-fails" True
    (isFail (validateAltType (JObj [("t", JStr "weird")])))
  boolLeg ref "case-pass-through" False
    (validateCase (const Pass) minimalCase == Pass)
  boolLeg ref "case-nested-fail-refuses" True
    (failPrefix "R-CASE:" (validateCase (const (Fail "boom")) minimalCase))
  boolLeg ref "case-nonobject-scrut-fails" True
    (isFail (validateCase (const Pass)
      (JObj [("alt_type", JObj [("t", JStr "poly")]), ("alts", JArr []),
              ("binder", caseBinder), ("e", JStr "case"), ("scrut", JNum "0")])))
  where
    caseBinder = JObj
      [ ("id", JObj
          [ ("entity", JStr "binding")
          , ("name", JStr "x")
          , ("ns", JStr "v")
          , ("ord", JNum "0")
          ])
      , ("reps", JArr [])
      ]
    minimalCase = JObj
      [ ("alt_type", JObj [("t", JStr "poly")])
      , ("alts", JArr [])
      , ("binder", caseBinder)
      , ("e", JStr "case")
      , ("scrut", JObj [])
      ]

-- ---------------------------------------------------------------------------
-- ExprValidate legs.
-- ---------------------------------------------------------------------------

globalIdent :: JVal
globalIdent = JObj
  [ ("entity", JStr "binding")
  , ("module", JStr "M")
  , ("name", JStr "g")
  , ("ns", JStr "v")
  , ("unit", JStr "main")
  ]

localArg :: String -> Int -> JVal
localArg name ord = JObj
  [ ("var", JObj
      [ ("entity", JStr "binding")
      , ("name", JStr name)
      , ("ns", JStr "v")
      , ("ord", JNum (show ord))
      ])
  ]

numberLit :: JVal
numberLit = JObj
  [ ("l", JStr "number")
  , ("type", JStr "int")
  , ("value", JStr "0")
  ]

exprLegs :: IORef Counts -> IO ()
exprLegs ref = do
  boolLeg ref "lit-number-pass" False
    (validateLit (JObj
      [ ("l", JStr "number"), ("type", JStr "int"), ("value", JStr "42")]) == Pass)
  boolLeg ref "lit-char-pass" False
    (validateLit (JObj [("l", JStr "char"), ("value", JStr "65")]) == Pass)
  boolLeg ref "lit-string-pass" False
    (validateLit (JObj [("l", JStr "string"), ("bytes", JStr "6162")]) == Pass)
  boolLeg ref "lit-unknown-fails" True
    (isFail (validateLit (JObj [("l", JStr "weird")])))
  boolLeg ref "lit-bad-hex-fails" True
    (isFail (validateLit (JObj [("l", JStr "string"), ("bytes", JStr "zz")])))
  boolLeg ref "lit-odd-hex-fails" True
    (isFail (validateLit (JObj [("l", JStr "string"), ("bytes", JStr "abc")])))
  boolLeg ref "arg-var-pass" False
    (validateArg (JObj [("var", globalIdent)]) == Pass)
  boolLeg ref "arg-lit-pass" False
    (validateArg (JObj [("lit", JObj [("l", JStr "null-addr")])]) == Pass)
  boolLeg ref "arg-both-fails" True
    (isFail (validateArg (JObj
      [ ("var", globalIdent), ("lit", JObj [("l", JStr "null-addr")])])))
  boolLeg ref "arg-neither-fails" True
    (isFail (validateArg (JObj [])))
  boolLeg ref "identity-global-pass" False
    (validateIdentity globalIdent == Pass)
  boolLeg ref "identity-local-pass" False
    (validateIdentity (JObj
      [ ("entity", JStr "binding")
      , ("name", JStr "x")
      , ("ns", JStr "v")
      , ("ord", JNum "3")
      ]) == Pass)
  boolLeg ref "identity-bad-ns-fails" True
    (isFail (validateIdentity (JObj
      [ ("entity", JStr "binding")
      , ("name", JStr "x")
      , ("ns", JStr "q")
      , ("ord", JNum "3")
      ])))
  boolLeg ref "local-binder-pass" False
    (validateLocalBinder (JObj
      [ ("id", JObj
          [ ("entity", JStr "binding")
          , ("name", JStr "x")
          , ("ns", JStr "v")
          , ("ord", JNum "0")
          ])
      , ("reps", JArr [JStr "lifted"])
      ]) == Pass)
  boolLeg ref "op-primop-pass" False
    (validateOp (JObj [("k", JStr "primop"), ("name", JStr "add")]) == Pass)
  boolLeg ref "op-unknown-fails" True
    (isFail (validateOp (JObj [("k", JStr "weird")])))
  boolLeg ref "expr-lit-pass" False
    (validateExpr (JObj [("e", JStr "lit"), ("lit", JObj [("l", JStr "null-addr")])]) == Pass)
  boolLeg ref "expr-lit-number-pass" False
    (validateExpr (JObj [("e", JStr "lit"), ("lit", numberLit)]) == Pass)
  boolLeg ref "expr-app-pass" False
    (validateExpr (JObj
      [ ("args", JArr [localArg "x" 0])
      , ("e", JStr "app")
      , ("fun", globalIdent)
      ]) == Pass)
  boolLeg ref "expr-case-uncovered" False
    (validateExpr (JObj [("e", JStr "case")]) /= Pass)
  boolLeg ref "expr-unknown-uncovered" True
    (validateExpr (JObj [("e", JStr "seq")]) /= Pass)
  boolLeg ref "expr-missing-e-uncovered" True
    (validateExpr (JObj []) /= Pass)

-- ---------------------------------------------------------------------------
-- Shared JSTG document builders (canonical key order, no whitespace).
-- ---------------------------------------------------------------------------

-- | Minimal document shell; @bindings@ and @externals@ fragments splice in.
docShell :: String -> String -> String
docShell bindings externals =
  "{\"bindings\":" ++ bindings ++ ",\"constructors\":[],\"externals\":" ++ externals
    ++ ",\"format\":\"jstg\",\"interface\":{},\"module\":{\"name\":\"M\",\"unit\":\"main\"}"
    ++ ",\"opt\":\"O1\",\"opt_flags\":[],\"producer\":{},\"profile\":{},\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}"

-- | Top-level global binder head.
topBinder :: String -> String
topBinder name =
  "{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]}"

-- | Top-level internal binder head with an ordinal.
topInternal :: String -> Int -> String
topInternal name ord =
  "{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"ord\":" ++ show ord
    ++ ",\"unit\":\"main\"},\"reps\":[\"lifted\"]}"

-- | Top-level @string@ item.
stringItem :: String -> String
stringItem name =
  "{\"binder\":" ++ topBinder name ++ ",\"bytes\":\"00\",\"kind\":\"string\"}"

-- | Top-level @bind@ item pairing a binder head with an @RHS@ fragment.
bindItem :: String -> String -> String
bindItem binder rhs =
  "{\"binds\":[{\"binder\":" ++ binder ++ ",\"rhs\":" ++ rhs ++ "}],\"kind\":\"bind\",\"rec\":false}"

-- | Constructor @RHS@ (arguments unchecked by the binder slice).
conRhs :: String
conRhs = "{\"args\":[],\"ccs\":\"current\",\"con\":{},\"kind\":\"con\"}"

-- | Closure @RHS@ over local formals with a literal body.
closureRhs :: String -> String
closureRhs formals =
  "{\"args\":[" ++ formals ++ "],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}"
    ++ ",\"ccs\":\"current\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}"

-- | Local formal binder head.
localFormal :: String -> Int -> String
localFormal name ord =
  "{\"id\":{\"entity\":\"binding\",\"name\":\"" ++ name ++ "\",\"ns\":\"v\",\"ord\":"
    ++ show ord ++ "},\"reps\":[\"int\"]}"

-- | Parse a document shell fragment or record the failure.
parseDoc :: IORef Counts -> String -> String -> IO (Maybe JVal)
parseDoc ref name source = case parseJson source of
  Right val -> pure (Just val)
  Left err -> do
    hPutStrLn stderr ("BADFIXTURE " ++ name ++ ": " ++ err)
    runLeg ref ("parse-" ++ name) False (pure False)
    pure Nothing

-- | Document leg: parse the shell, then check the verdict.
docLeg :: IORef Counts -> String -> Bool -> (JVal -> Bool)
       -> String -> String -> IO ()
docLeg ref name isRefusal check bindings externals =
  runLeg ref name isRefusal $ do
    parsed <- parseDoc ref name (docShell bindings externals)
    pure (maybe False check parsed)

-- ---------------------------------------------------------------------------
-- BinderValidate legs.
-- ---------------------------------------------------------------------------

binderLegs :: IORef Counts -> IO ()
binderLegs ref = do
  docLeg ref "binder-empty-pass" False (isPass . validateBinders) "[]" "[]"
  docLeg ref "binder-string-pass" False (isPass . validateBinders)
    ("[" ++ stringItem "w1" ++ "]") "[]"
  docLeg ref "binder-bind-con-pass" False (isPass . validateBinders)
    ("[" ++ bindItem (topBinder "f") conRhs ++ "]") "[]"
  docLeg ref "binder-dup-fails" True (failPrefix "V3.2" . validateBinders)
    ("[" ++ stringItem "w" ++ "," ++ stringItem "w" ++ "]") "[]"
  docLeg ref "binder-wrong-module-fails" True (failPrefix "V3.2" . validateBinders)
    ("[" ++ bindItem (topBinderOther "f") conRhs ++ "]") "[]"
  docLeg ref "binder-internal-gap-fails" True (failPrefix "V3.3" . validateBinders)
    ("[" ++ "{\"binds\":[{\"binder\":" ++ topInternal "g" 0 ++ ",\"rhs\":" ++ conRhs
      ++ "},{\"binder\":" ++ topInternal "g" 2 ++ ",\"rhs\":" ++ conRhs
      ++ "}],\"kind\":\"bind\",\"rec\":false}" ++ "]") "[]"
  docLeg ref "binder-internal-first-one-fails" True (failPrefix "V3.3" . validateBinders)
    ("[" ++ "{\"binds\":[{\"binder\":" ++ topInternal "g" 1 ++ ",\"rhs\":" ++ conRhs
      ++ "},{\"binder\":" ++ topInternal "g" 0 ++ ",\"rhs\":" ++ conRhs
      ++ "}],\"kind\":\"bind\",\"rec\":false}" ++ "]") "[]"
  docLeg ref "binder-internal-ok-pass" False (isPass . validateBinders)
    ("[" ++ "{\"binds\":[{\"binder\":" ++ topInternal "g" 0 ++ ",\"rhs\":" ++ conRhs
      ++ "},{\"binder\":" ++ topInternal "g" 1 ++ ",\"rhs\":" ++ conRhs
      ++ "}],\"kind\":\"bind\",\"rec\":false}" ++ "]") "[]"
  docLeg ref "binder-local-dup-formal-fails" True (failPrefix "V3.4" . validateBinders)
    ("[" ++ bindItem (topBinder "f")
      (closureRhs (localFormal "a" 0 ++ "," ++ localFormal "a" 0)) ++ "]") "[]"
  docLeg ref "binder-local-reset-pass" False (isPass . validateBinders)
    ("[" ++ bindItem (topBinder "f") (closureRhs (localFormal "a" 0))
      ++ "," ++ bindItem (topBinder "g") (closureRhs (localFormal "a" 0)) ++ "]") "[]"
  docLeg ref "binder-rootmain-pass" False (isPass . validateBinders)
    ("[" ++ bindItem rootMainBinder conRhs ++ "]") "[]"
  timingLeg ref "binder-scale-strings" $ do
    parsed <- parseDoc ref "binder-scale" (docShell
      ("[" ++ intercalate "," [stringItem ("s" ++ show i) | i <- [1 .. 6000 :: Int]] ++ "]") "[]")
    pure (maybe False (isPass . validateBinders) parsed)
  timingLeg ref "binder-scale-ordinals" $ do
    parsed <- parseDoc ref "binder-scale-ord" (docShell
      ("[" ++ "{\"binds\":["
        ++ intercalate "," ["{\"binder\":" ++ topInternal "g" i ++ ",\"rhs\":" ++ conRhs ++ "}"
                           | i <- [0 .. 2000 :: Int]] ++ "],\"kind\":\"bind\",\"rec\":false}" ++ "]") "[]")
    pure (maybe False (isPass . validateBinders) parsed)
  where
    topBinderOther name =
      "{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"Other\",\"name\":\""
        ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]}"
    rootMainBinder =
      "{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]}"

-- ---------------------------------------------------------------------------
-- ExternalValidate legs.
-- ---------------------------------------------------------------------------

extIdent :: String -> String
extIdent name =
  "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"" ++ name
    ++ "\",\"ns\":\"v\",\"unit\":\"other\"}"

extEntry :: String -> String
extEntry name =
  "{\"arity\":0,\"details\":{},\"id\":" ++ extIdent name ++ ",\"lf\":{}}"

closureFree :: String -> String
closureFree free =
  "{\"args\":[],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}"
    ++ ",\"ccs\":\"current\",\"free\":[" ++ free ++ "],\"kind\":\"closure\",\"update\":\"reentrant\"}"

pad4 :: Int -> String
pad4 i = replicate (4 - length s) '0' ++ s where s = show i

externalsLegs :: IORef Counts -> IO ()
externalsLegs ref = do
  docLeg ref "externals-empty-pass" False (isPass . validateExternals) "[]" "[]"
  docLeg ref "externals-used-pass" False (isPass . validateExternals)
    ("[" ++ bindItem (topBinder "f") (closureFree (extIdent "e1")) ++ "]")
    ("[" ++ extEntry "e1" ++ "]")
  docLeg ref "externals-dup-fails" True (failPrefix "duplicate external" . validateExternals)
    ("[" ++ bindItem (topBinder "f") (closureFree (extIdent "e1")) ++ "]")
    ("[" ++ extEntry "e1" ++ "," ++ extEntry "e1" ++ "]")
  docLeg ref "externals-unsorted-fails" True (failPrefix "canonical rendering order" . validateExternals)
    ("[" ++ bindItem (topBinder "f")
      (closureFree (extIdent "eb" ++ "," ++ extIdent "ea")) ++ "]")
    ("[" ++ extEntry "eb" ++ "," ++ extEntry "ea" ++ "]")
  docLeg ref "externals-home-fails" True (failPrefix "belongs to this document" . validateExternals)
    ("[" ++ bindItem (topBinder "f") conRhs ++ "]")
    ("[{\"arity\":0,\"details\":{},\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"h\",\"ns\":\"v\",\"unit\":\"main\"},\"lf\":{}}]")
  docLeg ref "externals-unused-fails" True (failPrefix "not used" . validateExternals)
    ("[" ++ bindItem (topBinder "f") conRhs ++ "]")
    ("[" ++ extEntry "ghost" ++ "]")
  timingLeg ref "externals-scale-4k" $ do
    let names = ["e" ++ pad4 i | i <- [0 .. 3999 :: Int]]
        table = "[" ++ intercalate "," (map extEntry names) ++ "]"
        free = intercalate "," (map extIdent names)
    parsed <- parseDoc ref "externals-scale"
      (docShell ("[" ++ bindItem (topBinder "f") (closureFree free) ++ "]") table)
    pure (maybe False (isPass . validateExternals) parsed)

-- ---------------------------------------------------------------------------
-- FeatureValidate legs.
-- ---------------------------------------------------------------------------

-- | Document shell with an explicit @requires@ list.
docShellReq :: String -> String -> String -> String
docShellReq bindings externals requires =
  "{\"bindings\":" ++ bindings ++ ",\"constructors\":[],\"externals\":" ++ externals
    ++ ",\"format\":\"jstg\",\"interface\":{},\"module\":{\"name\":\"M\",\"unit\":\"main\"}"
    ++ ",\"opt\":\"O1\",\"opt_flags\":[],\"producer\":{},\"profile\":{},\"requires\":" ++ requires
    ++ ",\"tycons\":[],\"version\":\"2.2-draft\"}"

profilingClosure :: String
profilingClosure =
  "{\"args\":[],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}"
    ++ ",\"ccs\":\"singleton\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}"

labelBody :: String
labelBody = "{\"e\":\"lit\",\"lit\":{\"l\":\"label\",\"name\":\"f\",\"what\":\"function\"}}"

labelClosure :: String
labelClosure =
  "{\"args\":[],\"body\":" ++ labelBody
    ++ ",\"ccs\":\"current\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}"

vecBinder :: String
vecBinder = "{\"id\":{},\"reps\":[\"vec:8:int8\"]}"

featureLegs :: IORef Counts -> IO ()
featureLegs ref = do
  docLegReq ref "features-empty-pass" False isPass "[]" "[]" "[]"
  docLegReq ref "features-profiling-pass" False isPass
    ("[" ++ bindItem (topBinder "f") profilingClosure ++ "]") "[]" "[\"profiling\"]"
  docLegReq ref "features-vec-pass" False isPass
    ("[" ++ "{\"binds\":[{\"binder\":" ++ vecBinder ++ ",\"rhs\":" ++ closureRhs "" ++ "}],\"kind\":\"bind\",\"rec\":false}" ++ "]")
    "[]" "[\"vec\"]"
  docLegReq ref "features-label-ffi-pass" False isPass
    ("[" ++ bindItem (topBinder "f") labelClosure ++ "]") "[]" "[\"ffi\"]"
  docLegReq ref "features-missing-fails" True isFail
    ("[" ++ bindItem (topBinder "f") profilingClosure ++ "]") "[]" "[]"
  docLegReq ref "features-extra-fails" True isFail
    ("[" ++ bindItem (topBinder "f") (closureRhs "") ++ "]") "[]" "[\"ffi\"]"
  where
    docLegReq r name isRefusal check bindings externals requires =
      runLeg r name isRefusal $ do
        parsed <- parseDoc r name (docShellReq bindings externals requires)
        pure (maybe False (check . validateFeatures) parsed)

-- ---------------------------------------------------------------------------
-- Composer legs (ComposerCheck-style envelope, copied builders).
-- ---------------------------------------------------------------------------

cEnvelope :: String -> String
cEnvelope bindings =
  "{\"bindings\":" ++ bindings
    ++ ",\"constructors\":[],\"externals\":[],\"format\":\"jstg\""
    ++ ",\"interface\":{\"hash\":\"0123456789abcdef0123456789abcdef\",\"imports\":[]}"
    ++ ",\"module\":{\"name\":\"M\",\"unit\":\"main\"},\"opt\":\"O1\",\"opt_flags\":[]"
    ++ ",\"producer\":{\"frontend\":\"ghc\",\"ghc\":\"9.14\"}"
    ++ ",\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
    ++ "\"profile_id\":\"p\",\"source_profile\":\"s\",\"word_bits\":64}"
    ++ ",\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}"

cTopBinder :: String -> String -> String
cTopBinder name reps =
  "{\"exported\":true,"
    ++ "\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":" ++ reps ++ "}"

cTopEntry :: String -> String -> String
cTopEntry name rhs =
  "{\"binder\":" ++ cTopBinder name "[\"lifted\"]" ++ ",\"rhs\":" ++ rhs ++ "}"

cBindItem :: String -> String -> String
cBindItem rec binds =
  "{\"binds\":[" ++ binds ++ "],\"kind\":\"bind\",\"rec\":" ++ rec ++ "}"

cClosureRhs :: String -> String -> String -> String
cClosureRhs args free body =
  "{\"args\":" ++ args ++ ",\"body\":" ++ body
    ++ ",\"ccs\":\"dont-care\",\"free\":" ++ free
    ++ ",\"kind\":\"closure\",\"update\":\"reentrant\"}"

cLitBody :: String
cLitBody = "{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}"

composerLegs :: IORef Counts -> IO ()
composerLegs ref = do
  runLeg ref "composer-app-pass" False $
    pure (validateComposedJson
      (cEnvelope ("[" ++ cBindItem "false" (cTopEntry "fApp" (cClosureRhs "[]" "[]" cLitBody)) ++ "]"))
      == Pass)
  runLeg ref "composer-bad-rep-fails" True $
    pure (isFail (validateComposedJson
      (cEnvelope ("[" ++ cBindItem "false"
        ("{\"binder\":" ++ cTopBinder "fRep" "[\"int128\"]"
          ++ ",\"rhs\":" ++ cClosureRhs "[]" "[]" cLitBody ++ "}") ++ "]"))))
  runLeg ref "composer-unknown-e-uncovered" False $
    pure (validateComposedJson
      (cEnvelope ("[" ++ cBindItem "false"
        (cTopEntry "fSeq" (cClosureRhs "[]" "[]" "{\"e\":\"seq\",\"x\":1}")) ++ "]"))
      /= Pass)
  runLeg ref "composer-syntax-fails" True $
    pure (isFail (validateComposedJson "{"))
  timingLeg ref "composer-scale-800" $
    pure (validateComposedJson
      (cEnvelope ("[" ++ intercalate ","
        [cBindItem "false" (cTopEntry ("c" ++ show i) (cClosureRhs "[]" "[]" cLitBody))
        | i <- [1 .. 800 :: Int]] ++ "]"))
      == Pass)

-- ---------------------------------------------------------------------------
-- Main.
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ref <- newCounts
  unlitLegs ref
  cppLegs ref
  cacheKeyLegs ref
  execBindingLegs ref
  producerLegs ref
  wrapperLegs ref
  boundedInputLegs ref
  canonicalLegs ref
  caseLegs ref
  exprLegs ref
  binderLegs ref
  externalsLegs ref
  featureLegs ref
  composerLegs ref
  (passed, failed, refusals) <- readIORef ref
  putStrLn ("B3CHECK pass=" ++ show passed ++ " fail=" ++ show failed ++ " refusals=" ++ show refusals)
  if failed == 0 then pure () else exitFailure

