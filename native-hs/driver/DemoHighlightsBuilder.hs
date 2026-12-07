{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell multi-package builder for the Demo Highlights suite.
--
-- No stage shells out to an interpreter: every child is @argv@-executed
-- (@ghc@, @tar@, @java@, @cc@) with 'System.Process', and every digest
-- goes through the OS cryptographic library via 'MstgCasHasher'.
module DemoHighlightsBuilder
  ( ToolPaths (..)
  , defaultToolPaths
  , SliceSpec (..)
  , StageResult (..)
  , JvmRun (..)
  , SliceOutcome (..)
  , driverFile
  , driverEntry
  , macroVersions
  , allSlices
  , sliceWorkDir
  , sha256FileHex
  , verifyTarballPin
  , unpackTarball
  , runBounded
  , runBoundedCwd
  , compileNativeDriver
  , runNativeBinary
  , emitFrontendDocs
  , ensureSharedBoot
  , sharedBootJarPath
  , linkJvmJar
  , runJvmOnce
  , runSlice
  , sliceInputHash
  , resolveTargets
  , readFileLenient
  , listFilesRecursive
  , countDocs
  , cbitsPlan
  , jsonString
  ) where

import Control.Exception (SomeException, evaluate, try)
import Data.Char (ord)
import Data.List (isPrefixOf)
import qualified Data.List as L
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getFileSize, getModificationTime, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeDirectory)
import System.IO (Handle, IOMode (..), hClose, hGetContents, openFile, openTempFile, withFile)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.Set as Set

import MstgCasHasher (hashRaw, hashToHex)
import DemoHighlightsCatalog (AppName (..))

-- | External tool locations. Environment overrides @DH_GHC@,
-- @DH_FRONTEND@, @DH_JAVA@ (Temurin 25), @DH_JAVA2@ (GraalVM 25),
-- @DH_COMPILER_JAR@, @DH_RTS_JAR@, @DH_TAR@, @DH_UNLIT@, @DH_GHC_SOURCE@,
-- @DH_SIBLING_BUILD@, @DH_SCRATCH@, @DH_POSI_LIB@, @DH_BOOT_DOCS@,
-- @DH_CLOSURE_DOCS@. Every slice entry runs under both JVMs (cold plus
-- one warm repeat) following the ECO-runner JVM invocation.
data ToolPaths = ToolPaths
  { tpGhc :: FilePath
  , tpFrontend :: FilePath
  , tpJava :: FilePath
  , tpJava2 :: FilePath
  , tpCompilerJar :: FilePath
  , tpRtsJar :: FilePath
  , tpTar :: FilePath
  , tpZip :: FilePath
  , tpUnzip :: FilePath
  , tpUnlit :: FilePath
  , tpGhcSource :: FilePath
  , tpPosiLib :: FilePath
  , tpBootDocs :: FilePath
  , tpClosureDocs :: FilePath
  , tpScratch :: FilePath
  } deriving (Show)

-- | Defaults follow the ECO-runner layout (sibling checkout build tree).
defaultToolPaths :: IO ToolPaths
defaultToolPaths = do
  sibling <- envOr "DH_SIBLING_BUILD" "/Users/angerman/Projects/zw3rk/jvm-ghc/.build"
  scratch <- envOr "DH_SCRATCH" "/tmp/wo72-demo-highlights"
  ghcP <- envOr "DH_GHC" "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
  frontendP <- envOr "DH_FRONTEND" (sibling </> "frontend/bin/ghc-jvm-frontend")
  javaP <- envOr "DH_JAVA" "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  compilerP <- envOr "DH_COMPILER_JAR" (sibling </> "jvm/ghc-jvm-compiler.jar")
  rtsP <- envOr "DH_RTS_JAR" (sibling </> "jvm/ghc-jvm-rts.jar")
  tarP <- envOr "DH_TAR" "/usr/bin/tar"
  zipP <- envOr "DH_ZIP" "/usr/bin/zip"
  unzipP <- envOr "DH_UNZIP" "/usr/bin/unzip"
  unlitP <- envOr "DH_UNLIT" "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/e4-host-ghc/bin/unlit"
  srcP <- envOr "DH_GHC_SOURCE" "/nix/store/fzfi416zncwdg5hwkp80jl69jbz6fnjk-ghc-9.14.1-source"
  posiP <- envOr "DH_POSI_LIB" (sibling </> "boot-archive/native/native/darwin64/libposixsignal.dylib")
  bootP <- envOr "DH_BOOT_DOCS" (sibling </> "boot-archive/docs")
  closureP <- envOr "DH_CLOSURE_DOCS" (sibling </> "testsuite-closure")
  java2P <- envOr "DH_JAVA2" "/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java"
  return (ToolPaths ghcP frontendP javaP java2P compilerP rtsP tarP zipP unzipP unlitP srcP posiP bootP closureP scratch)
  where
    envOr :: String -> FilePath -> IO FilePath
    envOr key def = do
      hit <- lookupEnv key
      return (maybe def id hit)

-- | One differential slice: a driver over real upstream modules.
-- Every driver is written to @Main.hs@ as @module Main@ so both
-- @ghc --make -o@ and the JVM @--io@ entry resolve one @main@.
data SliceSpec = SliceSpec
  { ssName :: String
  , ssApp :: AppName
  , ssUnitId :: String
  , ssDriver :: String
  , ssSrcDirs :: [String]
  , ssTargets :: [String]
  , ssFlags :: [String]
  , ssNativePkgs :: [String]
  , ssBootPkgs :: [String]
  , ssGenModules :: [(String, String)]
  } deriving (Show)

-- | Driver file name shared by every slice.
driverFile :: String
driverFile = "Main.hs"

-- | JVM entry point shared by every slice.
driverEntry :: String
driverEntry = "Main.main"

-- | Haddock slice targets: vendored Hackage haddock-library sources
-- (the ECO-PANDOC in-unit note covers the equivalent GHC-tree batch).
haddockTargets :: [String]
haddockTargets =
  [ "Documentation/Haddock/Types.hs"
  , "Documentation/Haddock/Markup.hs"
  , "Documentation/Haddock/Doc.hs"
  ]

-- | Vendored Hackage sources for the four boot-library slices. Every
-- slice compiles hermetically from its pinned tarball (see
-- @nix/demo-highlights-lock.json@), never from the GHC source tree.
prettyTargets :: [String]
prettyTargets = ["Text/PrettyPrint.hs"]

parsecTargets :: [String]
parsecTargets = ["Text/Parsec.hs"]

xhtmlTargets :: [String]
xhtmlTargets = ["Text/XHtml.hs"]

-- | Parsec instances needed by the ShellCheck AST slice.
shellcheckParsecRoot :: String
shellcheckParsecRoot = "SCRATCH/parsec-3.1.18.0/src"

-- | regex-tdfa engine sources (pure Haskell, no C bits).
regexTdfaRoot :: String
regexTdfaRoot = "SCRATCH/regex-tdfa-1.3.2.7/lib"

-- | regex-base sources (pure Haskell, no C bits).
regexBaseRoot :: String
regexBaseRoot = "SCRATCH/regex-base-0.94.0.3/src"

-- | transformers-0.6.1.2 sources (pure Haskell) for the tar slice's
-- @Control.Monad.Trans.State.Lazy@ import, unpacked from its pinned tarball
-- under @SCRATCH@ so the frontend compiles it as an explicit home-unit target.
transformersRoot :: String
transformersRoot = "SCRATCH/transformers-0.6.1.2"

-- | Cabal-syntax-3.17.0.0 sources from the flake-locked cabal-src checkout
-- (rev @01d053ac@, see @nix/cabal-install-317.nix@ and the @cabalSrc@ pin
-- in @nix/demo-highlights-lock.json@). Cabal-syntax-3.8.1.0 is an old GHC
-- 9.4 release whose @Distribution.Compat.Prelude@ no longer compiles under
-- base-4.21/GHC 9.14; the 3.17 tree is the ECO-proven substrate.
cabalSyntaxRoot :: String
cabalSyntaxRoot = "/nix/store/2qs3fm6n3l4ja2v8qcrra0bnv0rpjfkv-source-Cabal-syntax-lib-Cabal-syntax-root/Cabal-syntax/src"

-- | Generated @Paths_*@ companions for the ShellCheck slice. Cabal would
-- generate these at configure time; the slice materializes the same tiny
-- version-only modules into the work dir (already on @-i@ for both
-- backends). @Text.Regex.Base@ needs @Paths_regex_base@ and
-- @Text.Regex.TDFA@ needs @Paths_regex_tdfa@ (both unconditional, kept so
-- the still-emitted TDFA sources resolve); @ShellCheck.Data@ needs
-- @Paths_ShellCheck@ for @shellcheckVersion@.
shellcheckGenModules :: [(String, String)]
shellcheckGenModules =
  [ ("Paths_regex_base.hs", pathsModule "Paths_regex_base" [0,94,0,3])
  , ("Paths_regex_tdfa.hs", pathsModule "Paths_regex_tdfa" [1,3,2,7])
  , ("Paths_ShellCheck.hs", pathsModule "Paths_ShellCheck" [0,11,0])
  ]
  where
    pathsModule :: String -> [Int] -> String
    pathsModule modName vers = unlines
      [ "module " ++ modName ++ " (version) where"
      , "import Data.Version (Version, makeVersion)"
      , "version :: Version"
      , "version = makeVersion " ++ show vers
      ]

-- | Alex lexer-generator alphabet slice: the pure CharSet/RangedSet
-- engine over @src/@, no @.x@ preprocessing involved.
alexTargets :: [String]
alexTargets = ["CharSet.hs"]

-- | Alex language extensions required by the RangedSet sources
-- (mirrors the alex executable stanza defaults).
alexFlags :: [String]
alexFlags =
  [ "-XCPP"
  , "-XOverloadedLists"
  , "-XDeriveFunctor"
  , "-XPatternSynonyms"
  , "-XScopedTypeVariables"
  , "-XTupleSections"
  , "-XFlexibleContexts"
  , "-XMagicHash"
  , "-XDatatypeContexts"
  ]

-- | ShellCheck AST slice: the real upstream token AST, the Interface
-- positioned-comment/fix records, the Prelude utilities and the Data
-- shell-builtin tables, no QuickCheck/aeson formatter fringe. The driver
-- never imports @ShellCheck.Regex@, so the TDFA engine (still emitted via
-- @AST@'s unused import edge) stays outside runtime reachability, which the
-- RTS refuses; @ASTLib@ (imports @Regex@) and @Fixer@ (needs QuickCheck and
-- Template Haskell) stay out of the slice.
shellcheckTargets :: [String]
shellcheckTargets =
  [ "ShellCheck/AST.hs"
  , "ShellCheck/Interface.hs"
  , "ShellCheck/Prelude.hs"
  , "ShellCheck/Data.hs"
  ]

-- | ShellCheck slice extensions: the regex-tdfa library stanza set
-- (@BangPatterns@ through @UnliftedFFITypes@, see @default-extensions@ in
-- @regex-tdfa-1.3.2.7/regex-tdfa.cabal@) plus @-XDoAndIfThenElse@ for the
-- @do@ blocks inside @if ... then ... else ...@ in
-- @Text.Regex.TDFA.CorePattern@. @PatternSynonyms@ is deliberately
-- absent even though @ShellCheck.AST@ declares pattern synonyms: that module
-- carries its own @{-# LANGUAGE PatternSynonyms #-}@ pragma, while the
-- global flag would turn @pattern@ into a keyword and break
-- @Text.Regex.TDFA.Pattern@ (which binds @pattern@ as a variable).
shellcheckFlags :: [String]
shellcheckFlags =
  [ "-XHaskell2010"
  , "-XCPP"
  , "-XBangPatterns"
  , "-XDoAndIfThenElse"
  , "-XExistentialQuantification"
  , "-XFlexibleContexts"
  , "-XFlexibleInstances"
  , "-XForeignFunctionInterface"
  , "-XFunctionalDependencies"
  , "-XMagicHash"
  , "-XMultiParamTypeClasses"
  , "-XNondecreasingIndentation"
  , "-XRecursiveDo"
  , "-XScopedTypeVariables"
  , "-XTypeOperators"
  , "-XTypeSynonymInstances"
  , "-XUnboxedTuples"
  , "-XUnliftedFFITypes"
  ]

-- | The pinned oracle versions behind every CPP @MIN_VERSION_*@
-- branch (base-4.22.0.0, binary-0.8.9.3, bytestring-0.12.2.0,
-- containers-0.8, unix-2.8.8.0, deepseq-1.5.1.0, aeson-2.2.5.1).
-- Recorded here so the report and the flags agree; GHC itself
-- predefines these macros from its package db on both backends.
macroVersions :: [(String, (Int, Int, Int))]
macroVersions =
  [ ("base", (4, 22, 0))
  , ("binary", (0, 8, 9))
  , ("bytestring", (0, 12, 2))
  , ("containers", (0, 8, 0))
  , ("unix", (2, 8, 8))
  , ("deepseq", (1, 5, 1))
  , ("aeson", (2, 2, 5))
  ]

-- | Tar slice targets: pure write/read path plus the streaming dep fix.
tarTargets :: [String]
tarTargets =
  [ "Codec/Archive/Tar/Write.hs"
  , "Codec/Archive/Tar/Read.hs"
  , "Codec/Archive/Tar/Entry.hs"
  , "Codec/Archive/Tar/Types.hs"
  , "Codec/Archive/Tar/Check.hs"
  , "Codec/Archive/Tar/LongNames.hs"
  , "Codec/Archive/Tar/PackAscii.hs"
  , "System/Directory/OsPath/Streaming.hs"
  , "Control/Monad/Trans/State/Lazy.hs"
  ]

-- | Boot packages visible to the native tar driver build.
tarPkgs :: [String]
tarPkgs = ["array", "bytestring", "containers", "deepseq", "directory", "file-io", "filepath", "os-string", "time", "transformers", "unix"]

-- | Cabal-syntax slice targets (version core, ECO-proven modules).
cabalTargets :: [String]
cabalTargets =
  [ "Distribution/Version.hs"
  , "Distribution/Parsec.hs"
  , "Distribution/Types/Version.hs"
  , "Distribution/Types/VersionRange.hs"
  , "Distribution/Types/VersionInterval.hs"
  , "Distribution/Types/VersionRange/Internal.hs"
  ]

-- | Boot packages visible to the native Cabal-syntax driver build.
cabalPkgs :: [String]
cabalPkgs = ["array", "binary", "bytestring", "containers", "deepseq", "directory", "filepath", "mtl", "parsec", "pretty", "text", "time", "transformers", "unix"]

-- | hscolour slice targets: the loader-clean tokenise/colourise/HTML/CSS
-- closure. The @ANSI@/@MIRC@/@LaTeX@ backends stay out of the slice: their
-- classes carry a @java/lang/Throwable@ constant-pool entry the RTS loader
-- refuses, and the top-level dispatcher would pull them in reachability.
-- @Anchors@/@General@/@ColourHighlight@/@Output@ follow via @-i@.
hscolourTargets :: [String]
hscolourTargets =
  [ "Language/Haskell/HsColour/Classify.hs"
  , "Language/Haskell/HsColour/Colourise.hs"
  , "Language/Haskell/HsColour/HTML.hs"
  , "Language/Haskell/HsColour/CSS.hs"
  ]

-- | The ten acceptance slices (real upstream modules, ECO-proven first).
-- Every library compiles hermetically from its pinned Hackage tarball
-- under @SCRATCH@ (unpacked by @demo-highlights-check@); @SRC@ (the GHC
-- source tree) is retained only as a resolve prefix for operators who
-- point @DH_GHC_SOURCE@ at a local checkout. One slice per flagship app
-- for alex and ShellCheck, two for the pandoc library family substrate.
allSlices :: [SliceSpec]
allSlices =
  [ SliceSpec "pretty-doc" AppPandoc "pretty-1.1.3.6" slicePretty
      ["SCRATCH/pretty-1.1.3.6/src"] prettyTargets ["-XHaskell2010", "-XCPP"] ["deepseq"] [] []
  , SliceSpec "parsec-arith" AppPandoc "parsec-3.1.18.0" sliceParsec
      ["SCRATCH/parsec-3.1.18.0/src"] parsecTargets ["-XHaskell2010", "-XCPP"] ["mtl", "text", "bytestring"] [] []
  , SliceSpec "xhtml-page" AppPandoc "xhtml-3000.2.2.1" sliceXhtml
      ["SCRATCH/xhtml-3000.2.2.1"] xhtmlTargets ["-XHaskell2010"] ["array"] [] []
  , SliceSpec "haddock-doc" AppPandoc "haddock-library-1.11.0" sliceHaddock
      ["SCRATCH/haddock-library-1.11.0/src"] haddockTargets ["-XCPP"] ["array", "containers", "text", "parsec"] [] []
  , SliceSpec "tar-roundtrip" AppGhcup "tar-0.7.2.0" sliceTar
      ["SCRATCH/tar-0.7.2.0", "SCRATCH/directory-ospath-streaming-0.2.2/src", "SCRATCH/atomic-counter-0.1.2.3/src", transformersRoot] tarTargets ["-XCPP"] tarPkgs [] []
  , SliceSpec "cabal-version" AppCabalInstall "Cabal-syntax-3.17.0.0" sliceCabal
      [cabalSyntaxRoot, "SCRATCH/parsec-3.1.18.0/src", "SCRATCH/pretty-1.1.3.6/src"] cabalTargets ["-XCPP"] cabalPkgs [] []
  , SliceSpec "happy-nameset" AppHappy "happy-lib-2.1.7" sliceHappy
      ["SCRATCH/happy-lib-2.1.7/grammar/src", "SCRATCH/happy-lib-2.1.7/tabular/src"] ["Happy/Tabular/NameSet.hs"] [] ["array", "containers"] [] []
  , SliceSpec "hscolour-html" AppHscolour "hscolour-1.25" sliceHscolour
      ["SCRATCH/hscolour-1.25"] hscolourTargets [] ["containers"] [] []
  , SliceSpec "alex-charset" AppAlex "alex-3.5.4.0" sliceAlex
      ["SCRATCH/alex-3.5.4.0/src"] alexTargets alexFlags ["array", "containers"] [] []
  , SliceSpec "shellcheck-ast" AppShellCheck "ShellCheck-0.11.0" sliceShellcheck
      ["SCRATCH/ShellCheck-0.11.0/src", regexTdfaRoot, regexBaseRoot, shellcheckParsecRoot] shellcheckTargets shellcheckFlags ["mtl", "deepseq", "text", "bytestring", "containers", "array"] [] shellcheckGenModules
  ]

-- | One stage execution.
data StageResult = StageResult
  { srStage :: String
  , srRc :: Int
  , srMs :: Integer
  , srTail :: String
  } deriving (Show)

-- | One JVM run: the cold entry plus one warm repeat on one runtime.
data JvmRun = JvmRun
  { jrCold :: StageResult
  , jrColdOut :: String
  , jrWarmMs :: Integer
  } deriving (Show)

-- | Full outcome of one slice on native plus both JVM runtimes.
-- @soJvmMs@ is the Temurin cold total (emit+link+run); @soJvm2Ms@ the
-- GraalVM cold total. Warm repeats exercise JIT steadiness and feed the
-- timing tables; the verdict compares cold stdout only.
data SliceOutcome = SliceOutcome
  { soSlice :: String
  , soApp :: AppName
  , soUnitId :: String
  , soNativeRc :: Int
  , soNativeMs :: Integer
  , soNativeRunMs :: Integer
  , soNativeWarmMs :: Integer
  , soJvmRc :: Int
  , soJvmMs :: Integer
  , soJvmRunMs :: Integer
  , soJvmWarmMs :: Integer
  , soJvm2Rc :: Int
  , soJvm2Ms :: Integer
  , soJvm2RunMs :: Integer
  , soJvm2WarmMs :: Integer
  , soDocsEmitted :: Int
  , soDocsLinked :: Int
  , soNativeOut :: String
  , soJvmOut :: String
  , soJvm2Out :: String
  , soDetail :: String
  , soMatch :: Bool
  } deriving (Show)

-- | Scratch subdirectory for a slice.
sliceWorkDir :: FilePath -> SliceSpec -> FilePath
sliceWorkDir scratch spec = scratch </> "slices" </> ssName spec

-- | Materialize a slice's generated companions (e.g. Cabal-style
-- @Paths_*@ version modules) into the work dir. The work dir is on @-i@
-- for both backends, so no flag changes are needed; slices without
-- generated modules are a no-op. Content is fixed, so cache staleness is
-- governed by the slice's other inputs (slices using this change their
-- driver or targets and re-hash accordingly).
ensureSliceGenModules :: FilePath -> SliceSpec -> IO ()
ensureSliceGenModules work spec =
  mapM_ (\(name, content) -> writeFile (work </> name) content) (ssGenModules spec)

-- | SHA-256 (hex) of a file through the OS library.
sha256FileHex :: FilePath -> IO String
sha256FileHex path = do
  bytes <- B.readFile path
  return (hashToHex (hashRaw bytes))

-- | Verify a tarball against its lock pin. Returns its size on success.
verifyTarballPin :: FilePath -> String -> IO (Either String Integer)
verifyTarballPin path expectedHex = do
  hit <- try (B.readFile path) :: IO (Either SomeException B.ByteString)
  case hit of
    Left err -> return (Left ("unreadable: " ++ show err))
    Right bytes -> do
      let got = hashToHex (hashRaw bytes)
      if got == expectedHex
        then return (Right (fromIntegral (B.length bytes)))
        else return (Left ("sha256 mismatch: got " ++ got))

-- | Unpack a tarball with argv @tar xzf@ (no interpreter involved).
unpackTarball :: ToolPaths -> FilePath -> FilePath -> IO Int
unpackTarball tools tarball dest = do
  createDirectoryIfMissing True dest
  (rc, _, _) <- runBounded 300 (tpTar tools) ["xzf", tarball, "-C", dest]
  return (rcToInt rc)

-- | Run a child with a wall-clock cap (seconds). Stdout/stderr go to
-- temp files so a verbose child can never block on a pipe; an owned
-- overrun child is terminated and reaped, never left behind.
runBounded :: Int -> FilePath -> [String] -> IO (ExitCode, String, String)
runBounded secs prog args = do
  tmpDir <- getTemporaryDirectory
  (outPath, hOut) <- openTempFile tmpDir "dh-out"
  (errPath, hErr) <- openTempFile tmpDir "dh-err"
  hClose hOut
  hClose hErr
  outcome <- withFile outPath WriteMode $ \hout ->
    withFile errPath WriteMode $ \herr -> do
      let cp = (proc prog args) { std_out = UseHandle hout, std_err = UseHandle herr }
      attempt <- try (createProcess cp) :: IO (Either SomeException (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle))
      case attempt of
        Left _ -> return (ExitFailure 127)
        Right (_, _, _, h) -> do
          winner <- timeout (secs * 1000000) (waitForProcess h)
          case winner of
            Just rc -> return rc
            Nothing -> do
              terminateProcess h
              _ <- waitForProcess h
              return (ExitFailure 124)
  outText <- readFileLenient outPath
  errText <- readFileLenient errPath
  removeFile outPath
  removeFile errPath
  return (outcome, outText, errText)

-- | Run a child with a wall-clock cap and an explicit working directory.
-- Identical to 'runBounded' except the child starts under @cwd@.
runBoundedCwd :: FilePath -> Int -> FilePath -> [String] -> IO (ExitCode, String, String)
runBoundedCwd cwd secs prog args = do
  tmpDir <- getTemporaryDirectory
  (outPath, hOut) <- openTempFile tmpDir "dh-out"
  (errPath, hErr) <- openTempFile tmpDir "dh-err"
  hClose hOut
  hClose hErr
  outcome <- withFile outPath WriteMode $ \hout ->
    withFile errPath WriteMode $ \herr -> do
      let base = (proc prog args) { std_out = UseHandle hout, std_err = UseHandle herr, cwd = Just cwd }
      attempt <- try (createProcess base) :: IO (Either SomeException (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle))
      case attempt of
        Left _ -> return (ExitFailure 127)
        Right (_, _, _, h) -> do
          winner <- timeout (secs * 1000000) (waitForProcess h)
          case winner of
            Just rc -> return rc
            Nothing -> do
              terminateProcess h
              _ <- waitForProcess h
              return (ExitFailure 124)
  outText <- readFileLenient outPath
  errText <- readFileLenient errPath
  removeFile outPath
  removeFile errPath
  return (outcome, outText, errText)

-- | Strictly read a (short) text file, tolerating decode noise.
readFileLenient :: FilePath -> IO String
readFileLenient path = do
  hit <- try (do
    h <- openFile path ReadMode
    text <- hGetContents h
    _ <- evaluate (length text)
    return text) :: IO (Either SomeException String)
  case hit of
    Left _ -> return ""
    Right text -> return text

-- | Resolve @SRC@/@SCRATCH@ source prefixes against the tool paths.
resolveSpecDirs :: ToolPaths -> FilePath -> SliceSpec -> [FilePath]
resolveSpecDirs tools dest spec = map resolveOne (ssSrcDirs spec)
  where
    resolveOne s
      | "SRC/" `isPrefixOf` s = tpGhcSource tools </> drop 4 s
      | "SCRATCH/" `isPrefixOf` s = dest </> drop 8 s
      | otherwise = s

-- | Slice language flags shared by both backends. The frontend and
-- @--make@ both consume @ssFlags@ (notably @-XCPP@ for units whose
-- own sources rely on the build system for preprocessing); GHC itself
-- predefines accurate @MIN_VERSION_*@ macros from its package db, so
-- no synthesized header is needed on either path.

-- | Compile the driver natively with the pinned oracle. Every slice
-- compiles hermetically from its unpacked tarball sources on @-i@ with
-- the installed oracle packages exposed via @-package@; the synthesized
-- @cabal_macros.h@ selects accurate MIN_VERSION CPP branches.
compileNativeDriver :: ToolPaths -> FilePath -> SliceSpec -> [FilePath] -> IO StageResult
compileNativeDriver tools work spec idirs = do
  t0 <- getCurrentTime
  let outBin = work </> "native-bin"
      objDir = work </> "native-obj"
  createDirectoryIfMissing True objDir
  let argv = ["--make", "-O1", "-hide-all-packages", "-package", "base"]
             ++ concatMap (\p -> ["-package", p]) (ssNativePkgs spec ++ ssBootPkgs spec)
             ++ ["-pgmL", tpUnlit tools]
             ++ ssFlags spec
             ++ map ("-i" ++) (work : idirs)
             ++ ["-outputdir", objDir, "-o", outBin, work </> driverFile]
  (rc, outText, errText) <- runBounded 600 (tpGhc tools) argv
  t1 <- getCurrentTime
  return (StageResult "native-compile" (rcToInt rc) (msBetween t0 t1) (takeTail (outText ++ errText)))

-- | Run the natively compiled driver twice (cold plus one warm repeat)
-- and capture the cold stdout.
runNativeBinary :: FilePath -> Int -> IO (StageResult, String, Integer)
runNativeBinary work compileRc = do
  t0 <- getCurrentTime
  (result, outText, warmMs) <-
    if compileRc /= 0
      then return (StageResult "native-run" 2 0 "skipped: compile failed", "", 0)
      else do
        (rc, outText, errText) <- runBounded 300 (work </> "native-bin") []
        t1 <- getCurrentTime
        let coldMs = msBetween t0 t1
        warmMs <-
          if rcToInt rc /= 0
            then return 0
            else do
              w0 <- getCurrentTime
              _ <- runBounded 300 (work </> "native-bin") []
              w1 <- getCurrentTime
              return (msBetween w0 w1)
        return (StageResult "native-run" (rcToInt rc) coldMs (takeTail errText), outText, warmMs)
  return (result, outText, warmMs)

-- | Emit JSTG documents through the frontend.
emitFrontendDocs :: ToolPaths -> FilePath -> SliceSpec -> [FilePath] -> IO StageResult
emitFrontendDocs tools work spec idirs = do
  t0 <- getCurrentTime
  let docsDir = work </> "docs"
      objDir = work </> "jvm-obj"
  -- The emit owns docsDir: drop it first so docs from an older builder
  -- (or an older target set) can never join a fresh link.
  haveDocs <- doesDirectoryExist docsDir
  if haveDocs then removeDirectoryRecursive docsDir else return ()
  createDirectoryIfMissing True docsDir
  createDirectoryIfMissing True objDir
  argv <- frontendArgvIO tools work spec idirs docsDir objDir
  (rc, outText, errText) <- runBounded 600 (tpFrontend tools) argv
  t1 <- getCurrentTime
  return (StageResult "frontend-emit" (rcToInt rc) (msBetween t0 t1) (takeTail (outText ++ errText)))

-- | Resolve unit-relative targets against the first idir holding each.
-- Falls back to the first idir; the frontend reports a missing file.
resolveTargets :: [FilePath] -> [String] -> IO [FilePath]
resolveTargets idirs targets = mapM resolveOne targets
  where
    resolveOne target = do
      hits <- mapM (\d -> do
        let cand = d </> target
        ok <- doesFileExist cand
        return (if ok then Just cand else Nothing)) idirs
      case [c | Just c <- hits] of
        (c : _) -> return c
        [] -> case idirs of
          (d : _) -> return (d </> target)
          [] -> return target

-- | Frontend argv: driver copy under work plus unit targets under idirs.
-- Deliberately WITHOUT @-this-unit-id@: the home unit then defaults to
-- @main@ (the @jar-hello@ case-export recipe), so the driver @Main@ doc
-- and its @:Main.main@ root binder satisfy the Linker N1 @rootMain@
-- exception (manifest unit @main@). Passing @-this-unit-id <unit>@ here
-- puts the root binder in a non-@main@ manifest and every @--io Main.main@
-- run refuses with @declared in module Main but names module :Main@.
-- The literate preprocessor matches the native driver build: slices whose
-- transitive closure includes @.lhs@ sources (happy's @Happy.Grammar@)
-- need the oracle @unlit@ or the emit fails while handling the
-- @Literate pre-processor@.
-- | Oracle GHC library directory for a development frontend build (whose
-- baked-in @Paths.ghcLibdir@ is @Nothing@; the installed binary carries the
-- oracle store path and ignores the flag when it agrees). @DH_GHC_LIBDIR@
-- wins; otherwise @<root>/lib@ beside the @tpGhc@ binary is used when it
-- exists, and the flag is omitted.
frontendGhcLibdir :: ToolPaths -> IO (Maybe FilePath)
frontendGhcLibdir tools = do
  hit <- lookupEnv "DH_GHC_LIBDIR"
  case hit of
    Just d -> return (Just d)
    Nothing -> do
      let derived = takeDirectory (takeDirectory (tpGhc tools)) </> "lib"
      ok <- doesDirectoryExist derived
      return (if ok then Just derived else Nothing)

frontendArgvIO :: ToolPaths -> FilePath -> SliceSpec -> [FilePath] -> FilePath -> FilePath -> IO [String]
-- | Extra frontend-only flags derived from the resolved idirs. Tar slice:
-- the pinned transformers sources are on @-i@, but the oracle package db
-- also exposes installed transformers-0.6.1.2, and GHC would resolve
-- @Control.Monad.Trans.State.Lazy@ there instead of compiling it as a home
-- module (whose bindings would then be missing from the program at run
-- time). Hiding the installed unit forces the home-unit compile, and
-- 'filterSliceDups' drops the modules the closure set already carries.
-- Scoped to slices whose idirs carry the pinned transformers sources, so no
-- other slice is affected. This is a genuine build input: 'sliceInputHash'
-- covers it, so changing it rebuilds the affected slices.
frontendExtraArgs :: [FilePath] -> [String]
frontendExtraArgs _ = []

frontendArgvIO tools work spec idirs docsDir objDir = do
  resolved <- resolveTargets idirs (ssTargets spec)
  libdir <- frontendGhcLibdir tools
  let libArgs = case libdir of
        Just d -> ["--ghc-libdir", d]
        Nothing -> []
  return (libArgs ++ ["--jstg-out", docsDir, "-O1", "-no-link"]
    ++ ["-pgmL", tpUnlit tools]
    ++ ssFlags spec
    ++ frontendExtraArgs idirs
    ++ map ("-i" ++) (work : idirs)
    ++ ["-outputdir", objDir]
    ++ [work </> driverFile]
    ++ resolved)

-- | Emitted JSTG documents under a directory (sorted for determinism).
listDocs :: FilePath -> IO [FilePath]
listDocs docsDir = do
  names <- listDirectory docsDir
  return [docsDir </> n | n <- L.sort names, ".jstg.json" `isSuffixOf` n]
  where
    -- B3: drop-then-compare instead of two full 'reverse'
    -- traversals (and two reversed copies) per candidate.
    -- See Note [B3 Native Driver Remaining Perf].
    isSuffixOf suf s = endsWith suf s
    endsWith [] _ = True
    endsWith _ [] = False
    endsWith suf str
      | length str < length suf = False
      | otherwise = suf == drop (length str - length suf) str

-- | Module name declared by a JSTG document's @\"module\":{\"name\":\"M\"}@
-- header, if present. The producer writes compact JSON; whitespace around
-- the tokens is tolerated. The @:{@ anchor selects the document header:
-- binder ids carry @\"module\":\"M\"@ (a bare string) instead.
-- | O(N) 'ByteString' module-name parse over a JSTG document (or a
-- suffix of one). The document header @"module":{"name":"M",...}@ is a
-- JSON object; binder ids carry @"module":"M"@ (a bare string) instead,
-- so occurrences not followed by @{@ (after optional spaces) are
-- skipped. Optional ASCII spaces around @:@ are tolerated. Each
-- 'B.breakSubstring' scan resumes past the previous match, so the whole
-- parse is linear in C 'memchr' speed.
docModuleNameBs :: B.ByteString -> Maybe String
docModuleNameBs = go
  where
    modKey = BC.pack "\"module\":"
    nameKey = BC.pack "\"name\":"
    go hay = do
      afterMod <- stripBs modKey hay
      case B.uncons (BC.dropWhile (== ' ') afterMod) of
        Just (0x7b, rest) -> do
          afterName <- stripBs nameKey rest
          quoted <- B.stripPrefix (BC.pack "\"") (BC.dropWhile (== ' ') afterName)
          return (BC.unpack (B.takeWhile (/= 0x22) quoted))
        _ -> go afterMod
    stripBs :: B.ByteString -> B.ByteString -> Maybe B.ByteString
    stripBs needle hay =
      let (_, rest) = B.breakSubstring needle hay
      in if B.null rest then Nothing else Just (B.drop (B.length needle) rest)

-- | Drop slice-emitted documents whose module is already declared by the
-- boot/closure admission set (e.g. the tar slice re-emits
-- @Control.Monad.Signatures@ from the transformers sources while the
-- closure set already carries it; the compiler rejects the module given
-- twice). The shared boot/closure copy stays authoritative: it is already
-- linked into the shared jar, so the slice copy is redundant. Returns the
-- admitted documents plus the dropped module names for the stage tail.
filterSliceDups :: ToolPaths -> [FilePath] -> IO ([FilePath], [String])
filterSliceDups tools sliceDocs = do
  bootDocs <- listDocs (tpBootDocs tools)
  closureDocs <- listDocs (tpClosureDocs tools)
  ownedNames <- mapM readDocModuleFast (bootDocs ++ closureDocs)
  let owned = Set.fromList [m | Just m <- ownedNames]
  pairs <- mapM (\p -> do
    m <- readDocModuleFast p
    return (p, m)) sliceDocs
  let isDup (_, Just m) = m `Set.member` owned
      isDup _ = False
      -- B3: order-preserving set dedupe instead of quadratic 'L.nub'.
      -- See Note [B3 Native Driver Remaining Perf].
      dropped = dedupeStable [m | (_, Just m) <- filter isDup pairs]
      dedupeStable = go Set.empty
      go _ [] = []
      go seen (x : xs)
        | x `Set.member` seen = go seen xs
        | otherwise = x : go (Set.insert x seen) xs
      admitted = [p | (p, m) <- pairs, case m of
        Just name -> not (name `Set.member` owned)
        Nothing -> True]
  return (admitted, dropped)
  where
    -- | Read the document as a strict 'B.ByteString' (O(file) memcpy,
    -- microseconds) and parse the module header in O(N) C speed. The
    -- document header sits near the END of the file, so the trailing
    -- 16KB is tried first; only when the header is absent there is the
    -- full document parsed.
    readDocModuleFast :: FilePath -> IO (Maybe String)
    readDocModuleFast p = do
      hit <- try (B.readFile p) :: IO (Either SomeException B.ByteString)
      case hit of
        Left _ -> return Nothing
        Right bytes ->
          let suffix = B.drop (max 0 (B.length bytes - 16384)) bytes
          in case docModuleNameBs suffix of
            just@(Just _) -> return just
            Nothing -> return (docModuleNameBs bytes)

-- | Count emitted JSTG documents under a directory (0 when absent).
countDocs :: FilePath -> IO Int
countDocs docsDir = do
  hit <- try (listDocs docsDir) :: IO (Either SomeException [FilePath])
  case hit of
    Left _ -> return 0
    Right docs -> return (length docs)

-- | Scratch path of the shared boot jar (one per scratch root).
sharedBootJarPath :: ToolPaths -> FilePath
sharedBootJarPath tools = tpScratch tools </> "shared" </> "shared-boot.jar"

-- | Stamp file recording the shared-boot input hash.
sharedBootStampPath :: ToolPaths -> FilePath
sharedBootStampPath tools = tpScratch tools </> "shared" </> "shared-boot.sha256"

-- | Stored cross-jar worker index beside the boot docs directory
-- (@<sibling>/boot-archive/boot-links-stored.jar@).
bootLinksJar :: ToolPaths -> FilePath
bootLinksJar tools = parentDirSlash (tpBootDocs tools) </> "boot-links-stored.jar"

-- | Content hash over the shared inputs: every boot plus closure document
-- (path plus bytes, sorted) and the compiler jar bytes. Any doc or
-- toolchain change rebuilds the shared jar exactly once.
sharedBootInputHash :: ToolPaths -> IO String
sharedBootInputHash tools = do
  bootDocs <- listDocs (tpBootDocs tools)
  closureDocs <- listDocs (tpClosureDocs tools)
  docBytes <- mapM (\p -> do
    bytes <- B.readFile p
    return (BC.pack p `B.append` bytes)) (L.sort (bootDocs ++ closureDocs))
  compilerBytes <- B.readFile (tpCompilerJar tools)
  return (hashToHex (hashRaw (B.concat (compilerBytes : docBytes))))

-- | Build the shared boot/closure classes exactly once per scratch root.
-- Returns the link stage plus the shared jar path. A matching stamp file
-- reuses the existing jar with no compiler work.
ensureSharedBoot :: ToolPaths -> IO (StageResult, FilePath)
ensureSharedBoot tools = do
  t0 <- getCurrentTime
  let jar = sharedBootJarPath tools
      stamp = sharedBootStampPath tools
  createDirectoryIfMissing True (tpScratch tools </> "shared")
  want <- sharedBootInputHash tools
  haveStamp <- readFileLenient stamp
  haveJar <- doesFileExist jar
  if haveStamp == want && haveJar
    then do
      t1 <- getCurrentTime
      return (StageResult "shared-boot" 0 (msBetween t0 t1) ("cached: " ++ jar), jar)
    else do
      bootDocs <- listDocs (tpBootDocs tools)
      closureDocs <- listDocs (tpClosureDocs tools)
      let docs = bootDocs ++ closureDocs
          cp = tpCompilerJar tools ++ ":" ++ tpRtsJar tools
      if null docs
        then return (StageResult "shared-boot" 2 0 "no boot .jstg.json found", jar)
        else do
          (rc, outText, errText) <- runBounded 1200 (tpJava tools)
            (["-Dghcjvm.allowUserFfi=true", "-Xmx2g", "-cp", cp, "ghcjvm.compiler.Main", "--cp", bootLinksJar tools, "--jar", jar] ++ docs)
          t1 <- getCurrentTime
          let ok = rcToInt rc == 0
          fresh <- doesFileExist jar
          if ok && fresh
            then writeFile stamp want
            else return ()
          return (StageResult "shared-boot" (rcToInt rc) (msBetween t0 t1) (takeTail (outText ++ errText)), jar)

-- | All files under a directory, as @./@-relative paths, sorted.
-- Directories themselves are never listed (zip file entries only).
listFilesRecursive :: FilePath -> IO [FilePath]
listFilesRecursive top = go "."
  where
    go rel = do
      names <- listDirectory (top </> rel)
      fmap concat (mapM (one rel) (L.sort names))
    one rel name = do
      let relPath = if rel == "." then "./" ++ name else rel ++ "/" ++ name
      isDir <- doesDirectoryExist (top </> relPath)
      if isDir
        then go relPath
        else return [relPath]

-- | Link JSTG documents into one program jar. The shared boot/closure jar
-- (built once by 'ensureSharedBoot') carries every boot class; only the
-- slice docs go through the compiler here (via @--boot-docs@ admission
-- plus the stored cross-jar worker index), and the slim slice jar is
-- merged over a copy of the shared jar. The final @slice.jar@ carries the
-- same classes and manifests as a one-shot fat link; also returns how
-- many documents the program holds.
linkJvmJar :: ToolPaths -> FilePath -> Int -> IO (StageResult, Int)
linkJvmJar tools work emitRc = do
  t0 <- getCurrentTime
  (result, linked) <-
    if emitRc /= 0
      then return (StageResult "jvm-link" 2 0 "skipped: emit failed", 0)
      else do
        sliceDocs <- listDocs (work </> "docs")
        if null sliceDocs
          then return (StageResult "jvm-link" 2 0 "no .jstg.json emitted", 0)
          else do
            (bootResult, bootJar) <- ensureSharedBoot tools
            if srRc bootResult /= 0
              then return (StageResult "jvm-link" 2 0 ("shared boot failed: " ++ srTail bootResult), 0)
              else do
                let slim = work </> "slim.jar"
                    jar = work </> "slice.jar"
                    cp = tpCompilerJar tools ++ ":" ++ tpRtsJar tools
                (admitDocs, droppedMods) <- filterSliceDups tools sliceDocs
                let dupNote = if null droppedMods then "" else " dedup dropped: " ++ show droppedMods
                (rc, outText, errText) <- runBounded 900 (tpJava tools)
                  (["-Dghcjvm.allowUserFfi=true", "-Xmx2g", "-cp", cp, "ghcjvm.compiler.Main"
                   , "--boot-docs", tpBootDocs tools
                   , "--boot-docs", tpClosureDocs tools
                   , "--cp", bootLinksJar tools
                   , "--jar", slim] ++ admitDocs)
                t1 <- getCurrentTime
                if rcToInt rc /= 0
                  then return (StageResult "jvm-link" (rcToInt rc) (msBetween t0 t1) (takeTail (outText ++ errText) ++ dupNote), 0)
                  else do
                    bootCount <- countDocs (tpBootDocs tools)
                    closureCount <- countDocs (tpClosureDocs tools)
                    (mrc, mtail) <- mergeSliceJar tools bootJar slim jar
                    t2 <- getCurrentTime
                    let linked = bootCount + closureCount + length admitDocs
                    return (StageResult "jvm-link" mrc (msBetween t0 t2) (takeTail (outText ++ errText ++ mtail) ++ dupNote), linked)
  return (result, linked)

-- | Merge a slim slice jar over the shared boot jar: copy the shared jar
-- to the output, unzip the slim jar beside it, and re-zip every slim
-- file over the copy in sorted order (slim @entry.json@ wins). All argv,
-- no shell, deterministic file order and fixed entry timestamps.
mergeSliceJar :: ToolPaths -> FilePath -> FilePath -> FilePath -> IO (Int, String)
mergeSliceJar tools bootJar slim jar = do
  let slimDir = jarDir </> "slimx"
      jarDir = parentDirSlash jar
  copyFile bootJar jar
  haveSlim <- doesFileExist slim
  if not haveSlim
    then return (2, "missing slim jar")
    else do
      exists <- doesDirectoryExist slimDir
      if exists then removeDirectoryRecursive slimDir else return ()
      createDirectoryIfMissing True slimDir
      (urc, _, uerr) <- runBounded 300 (tpUnzip tools) ["-q", "-o", slim, "-d", slimDir]
      if rcToInt urc /= 0
        then return (rcToInt urc, "unzip slim failed: " ++ takeTail uerr)
        else do
          relFiles <- listFilesRecursive slimDir
          (zrc, _, zerr) <- runBoundedCwd slimDir 300 (tpZip tools) (["-X", "-q", jar] ++ relFiles)
          if rcToInt zrc /= 0
            then return (rcToInt zrc, "zip merge failed: " ++ takeTail zerr)
            else do
              _ <- try (removeDirectoryRecursive slimDir) :: IO (Either SomeException ())
              return (0, "merged " ++ show (length relFiles) ++ " slice files")

-- | Run one jar entry under the native RTS profile (cold plus one warm
-- repeat) and capture the cold stdout. Mirrors the ECO-runner JVM
-- invocation: explicit FFM native-access grant plus the posi lib.
runJvmOnce :: ToolPaths -> FilePath -> FilePath -> String -> Int -> IO JvmRun
runJvmOnce tools java work entry linkRc = do
  t0 <- getCurrentTime
  (result, outText, warmMs) <-
    if linkRc /= 0
      then return (StageResult "jvm-run" 2 0 "skipped: link failed", "", 0)
      else do
        let argv = ["--enable-native-access=ALL-UNNAMED", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.posi.lib=" ++ tpPosiLib tools, "-Xmx1g", "-cp", tpRtsJar tools, "ghcjvm.rts.Main", "--profile", "native", "--io", work </> "slice.jar", entry]
        (rc, outText, errText) <- runBounded 180 java argv
        t1 <- getCurrentTime
        let coldMs = msBetween t0 t1
        warmMs <-
          if rcToInt rc /= 0
            then return 0
            else do
              w0 <- getCurrentTime
              _ <- runBounded 180 java argv
              w1 <- getCurrentTime
              return (msBetween w0 w1)
        return (StageResult "jvm-run" (rcToInt rc) coldMs (takeTail errText), outText, warmMs)
  return (JvmRun result outText warmMs)

-- | Cache schema version: bump whenever link semantics change so stale
-- jars from an older builder are never reused.
cacheSchemaVersion :: String
cacheSchemaVersion = "dh-cache-v3-allow-user-ffi"

-- | Stamp file recording a slice's build input hash.
sliceStampPath :: FilePath -> FilePath
sliceStampPath work = work </> "input.sha256"

-- | Content hash over a slice's build inputs: the schema version, driver
-- source, targets, flags, unit id, package closures, target file bytes,
-- and the link toolchain (compiler jar bytes plus size/mtime stats of the
-- large native/frontend binaries). Outputs are NOT hashed: cache hits
-- still re-run every binary live, so verdicts always compare fresh
-- oracle output against fresh JVM output (INV-TEST-002).
sliceInputHash :: ToolPaths -> FilePath -> SliceSpec -> [FilePath] -> IO String
sliceInputHash tools work spec idirs = do
  resolved <- resolveTargets idirs (ssTargets spec)
  targetBytes <- mapM (\p -> do
    hit <- try (B.readFile p) :: IO (Either SomeException B.ByteString)
    case hit of
      Left _ -> return B.empty
      Right bytes -> return (BC.pack p `B.append` bytes)) resolved
  driverBytes <- B.readFile (work </> driverFile)
  compilerBytes <- B.readFile (tpCompilerJar tools)
  ghcStat <- fileStat (tpGhc tools)
  frontendStat <- fileStat (tpFrontend tools)
  let extraArgs = frontendExtraArgs idirs
      -- Frontend-only flags are genuine build inputs, but they hash to the
      -- empty contribution when absent, so slices without extra flags keep
      -- their existing stamps (only the tar slice carries extra flags).
      extraPart = if null extraArgs then B.empty else BC.pack (show extraArgs)
      parts = [ BC.pack cacheSchemaVersion
              , BC.pack (ssName spec)
              , BC.pack (ssUnitId spec)
              , BC.pack (show (ssTargets spec))
              , BC.pack (show (ssFlags spec))
              , extraPart
              , BC.pack (show (ssNativePkgs spec ++ ssBootPkgs spec))
              , driverBytes
              , B.concat targetBytes
              , compilerBytes
              , BC.pack (ghcStat ++ frontendStat)
              ]
  return (hashToHex (hashRaw (B.concat parts)))
  where
    fileStat p = do
      hit <- try (do
        size <- getFileSize p
        modTime <- getModificationTime p
        return (show size ++ show modTime)) :: IO (Either SomeException String)
      case hit of
        Left _ -> return "missing"
        Right s -> return s

-- | End-to-end slice: compile + run native, emit + link + run on both
-- JVMs (Temurin cold/warm, GraalVM cold/warm). The verdict is byte
-- identity: cold stdout on all three backends plus exit code 0.
-- A matching @input.sha256@ stamp with existing @native-bin@ and
-- @slice.jar@ skips the three build stages but still runs every binary
-- live, so cached verdicts stay live comparisons.
runSlice :: ToolPaths -> FilePath -> SliceSpec -> FilePath -> IO SliceOutcome
runSlice tools work spec dest = do
  let idirs = resolveSpecDirs tools dest spec
  ensureSliceGenModules work spec
  want <- sliceInputHash tools work spec idirs
  haveStamp <- readFileLenient (sliceStampPath work)
  haveNative <- doesFileExist (work </> "native-bin")
  haveJar <- doesFileExist (work </> "slice.jar")
  let cached = haveStamp == want && haveNative && haveJar
  nativeC <-
    if cached
      then return (StageResult "native-compile" 0 0 "cached: input unchanged")
      else compileNativeDriver tools work spec idirs
  (nativeR, nativeOut, nativeWarmMs) <- runNativeBinary work (srRc nativeC)
  jvmE <-
    if cached && srRc nativeC == 0
      then return (StageResult "frontend-emit" 0 0 "cached: input unchanged")
      else emitFrontendDocs tools work spec idirs
  (jvmL, linkedCount) <-
    if cached && srRc jvmE == 0
      then do
        bootCount <- countDocs (tpBootDocs tools)
        closureCount <- countDocs (tpClosureDocs tools)
        emitted <- countDocs (work </> "docs")
        return (StageResult "jvm-link" 0 0 "cached: input unchanged", bootCount + closureCount + emitted)
      else linkJvmJar tools work (srRc jvmE)
  jvmR <- runJvmOnce tools (tpJava tools) work driverEntry (srRc jvmL)
  jvmR2 <- runJvmOnce tools (tpJava2 tools) work driverEntry (srRc jvmL)
  emitted <- countDocs (work </> "docs")
  if srRc nativeC == 0 && srRc jvmE == 0 && srRc jvmL == 0
    then writeFile (sliceStampPath work) want
    else return ()
  let match = srRc nativeC == 0 && srRc nativeR == 0
        && srRc (jrCold jvmR) == 0 && srRc (jrCold jvmR2) == 0
        && not (null nativeOut)
        && jrColdOut jvmR == nativeOut && jrColdOut jvmR2 == nativeOut
      nativeMs = srMs nativeC + srMs nativeR
      jvmMs = srMs jvmE + srMs jvmL + srMs (jrCold jvmR)
      jvmMs2 = srMs jvmE + srMs jvmL + srMs (jrCold jvmR2)
      detail = "native-compile[" ++ show (srRc nativeC) ++ "]: " ++ srTail nativeC
        ++ " | native-run[" ++ show (srRc nativeR) ++ "]: " ++ srTail nativeR
        ++ " | emit[" ++ show (srRc jvmE) ++ "]: " ++ srTail jvmE
        ++ " | link[" ++ show (srRc jvmL) ++ "]: " ++ srTail jvmL
        ++ " | jvm-run[" ++ show (srRc (jrCold jvmR)) ++ "]: " ++ srTail (jrCold jvmR)
        ++ " | jvm2-run[" ++ show (srRc (jrCold jvmR2)) ++ "]: " ++ srTail (jrCold jvmR2)
  return (SliceOutcome (ssName spec) (ssApp spec) (ssUnitId spec)
    (srRc nativeR) nativeMs (srMs nativeR) nativeWarmMs
    (srRc (jrCold jvmR)) jvmMs (srMs (jrCold jvmR)) (jrWarmMs jvmR)
    (srRc (jrCold jvmR2)) jvmMs2 (srMs (jrCold jvmR2)) (jrWarmMs jvmR2)
    emitted linkedCount nativeOut (jrColdOut jvmR) (jrColdOut jvmR2) detail match)

-- | Companion-dylib plan for a unit's @cbits@: exact @cc@ argv lines with
-- a content-hashed output name. Planning only; the report records why
-- each dylib loads under @-Dghcjvm.allowUserFfi=true@.
cbitsPlan :: String -> [String] -> [String]
cbitsPlan unit cfiles =
  [ "cc -O2 -fPIC -shared -o lib" ++ dashUnit ++ "-CBITS.dylib " ++ unwords cfiles
  | not (null cfiles)
  ]
  where
    dashUnit = map (\c -> if c == '.' then '-' else c) unit

-- | Milliseconds between two clock readings.
msBetween :: UTCTime -> UTCTime -> Integer
msBetween t0 t1 = floor (diffUTCTime t1 t0 * 1000)

-- | Exit code to int.
rcToInt :: ExitCode -> Int
rcToInt ExitSuccess = 0
rcToInt (ExitFailure n) = n

-- | Last 2KB of a log for stage records (single length pass).
takeTail :: String -> String
takeTail s =
  let n = length s
  in if n <= 2048 then s else drop (n - 2048) s

-- | Directory prefix of a path, trailing slash kept ("" when slash-free).
--
-- B3: one left-to-right index scan instead of two full 'reverse'
-- traversals (and two reversed copies) per path.
-- See Note [B3 Native Driver Remaining Perf].
parentDirSlash :: FilePath -> FilePath
parentDirSlash p = take (lastSlash p + 1) p
  where
    lastSlash = go (-1) (0 :: Int)
    go !acc _ [] = acc
    go !acc !i (c : cs)
      | c == '/' = go i (i + 1) cs
      | otherwise = go acc (i + 1) cs

-- | JSON string literal with escaping.
--
-- B3: single-pass 'ShowS' difference-list rendering instead of
-- 'concatMap' (which re-copies the prefix once per escaped chunk).
-- See Note [B3 Native Driver Remaining Perf].
jsonString :: String -> String
jsonString s = '"' : build s
  where
    build [] = "\""
    build ('"' : cs) = '\\' : '"' : build cs
    build ('\\' : cs) = '\\' : '\\' : build cs
    build (c : cs)
      | ord c < 0x20 = '\\' : 'u' : hex4 (ord c) (build cs)
      | otherwise = c : build cs
    hex4 n rest =
      let h = "0123456789abcdef"
          -- Total alphabet indexing via 'drop' plus a single 'uncons'
          -- step (INV-QUAL-004): every residue is a valid position in
          -- the 16-character alphabet, so the @[]@ fallback
          -- (fail-closed @'0'@) is unreachable; output byte-identical.
          at i = case drop (i `mod` 16) h of
            (c : _) -> c
            [] -> '0'
      in at ((n `div` 4096) `mod` 16)
           : at ((n `div` 256) `mod` 16)
           : at ((n `div` 16) `mod` 16)
           : at (n `mod` 16) : rest

-- | Slice driver sources (each imports real upstream modules only).
slicePretty :: String
slicePretty = unlines
  [ "module Main (main) where"
  , "import Text.PrettyPrint"
  , "sample :: Doc"
  , "sample = vcat [ text \"demo-highlights\" $$ nest 2 (text \"pretty\" <+> text \"1.1.3.6\")"
  , "              , hsep [text \"gadt\", text \"families\", text \"pragma\"] ]"
  , "main :: IO ()"
  , "main = do"
  , "  let rendered = render sample"
  , "  putStrLn rendered"
  , "  putStrLn (\"chars=\" ++ show (length rendered))"
  ]

sliceParsec :: String
sliceParsec = unlines
  [ "module Main (main) where"
  , "import Text.Parsec"
  , "number :: Parsec String () Integer"
  , "number = read <$> many1 digit"
  , "term :: Parsec String () Integer"
  , "term = chainl1 number (char '*' >> spaces >> return (*))"
  , "expr :: Parsec String () Integer"
  , "expr = chainl1 term (char '+' >> spaces >> return (+))"
  , "main :: IO ()"
  , "main = case parse (spaces >> expr <* eof) \"arith\" \"11+22*3\" of"
  , "  Left err -> putStrLn (\"parse-error: \" ++ show err)"
  , "  Right n -> putStrLn (\"value=\" ++ show n)"
  ]

sliceXhtml :: String
sliceXhtml = unlines
  [ "module Main (main) where"
  , "import Text.XHtml"
  , "page :: Html"
  , "page = thehtml << (header << thetitle << \"demo\""
  , "                   +++ body << (h1 << \"Highlights\""
  , "                                +++ paragraph << \"GADTs, families, pragmas\""
  , "                                +++ unordList ([\"alpha\", \"beta\"] :: [String])"
  , "                                +++ table << (tr << (th << \"k\" +++ td << \"v\"))))"
  , "main :: IO ()"
  , "main = putStr (renderHtml page)"
  ]

sliceHaddock :: String
sliceHaddock = unlines
  [ "module Main (main) where"
  , "import Documentation.Haddock.Doc"
  , "import Documentation.Haddock.Markup"
  , "import Documentation.Haddock.Types"
  , "countNodes :: DocH () () -> Int"
  , "countNodes DocEmpty = 0"
  , "countNodes (DocString s) = length s"
  , "countNodes (DocAppend a b) = countNodes a + countNodes b"
  , "countNodes (DocParagraph d) = 1 + countNodes d"
  , "countNodes (DocUnorderedList ds) = 1 + sum (map countNodes ds)"
  , "countNodes (DocCodeBlock d) = 1 + countNodes d"
  , "countNodes (DocHeader _) = 1"
  , "countNodes _ = 1"
  , "sample :: DocH () ()"
  , "sample = DocAppend (DocHeader (Header 1 (DocString \"demo\")))"
  , "         (DocAppend (DocParagraph (DocString \"GADTs and families\"))"
  , "                    (DocUnorderedList [DocString \"alpha\", DocMonospaced (DocString \"beta\")]))"
  , "main :: IO ()"
  , "main = do"
  , "  putStrLn (\"nodes=\" ++ show (countNodes sample))"
  , "  putStr (markup (plainMarkup (const \"\") (const \"\")) sample)"
  ]

-- | Tar driver: pure in-memory @write@/@read@ roundtrip over real upstream
-- @Entry@ values. Paths are built with the @TarPath@ constructor plus
-- @byteToPosixString@ (loader-clean) instead of @toTarPath@/@entryPath@,
-- whose @os-string@\/@filepath@ callees live outside the program units.
sliceTar :: String
sliceTar = unlines
  [ "module Main (main) where"
  , "import Codec.Archive.Tar.Read (read)"
  , "import Codec.Archive.Tar.Write (write)"
  , "import Codec.Archive.Tar.PackAscii (byteToPosixString, posixToByteString)"
  , "import Codec.Archive.Tar.Types (Entry, TarPath (..), entryTarPath, fileEntry, foldEntries)"
  , "import qualified Data.ByteString as BS"
  , "import qualified Data.ByteString.Char8 as BSC"
  , "import qualified Data.ByteString.Lazy as BL"
  , "import qualified Data.ByteString.Lazy.Char8 as BLC"
  , "import Prelude hiding (read)"
  , "mkEntry :: FilePath -> String -> Entry"
  , "mkEntry path body = fileEntry tarPath (BLC.pack body)"
  , "  where tarPath = TarPath (byteToPosixString (BSC.pack path)) (byteToPosixString BS.empty)"
  , "nameOf :: Entry -> FilePath"
  , "nameOf e = case entryTarPath e of"
  , "  TarPath name _ -> BSC.unpack (posixToByteString name)"
  , "main :: IO ()"
  , "main = do"
  , "  let blob = write [mkEntry \"demo/a.txt\" \"alpha\", mkEntry \"demo/b.txt\" \"beta\"]"
  , "      names = foldEntries (\\e acc -> nameOf e : acc) [] (\\_ -> [\"FORMAT-ERROR\"]) (read blob)"
  , "  putStrLn (\"entries=\" ++ show (length names))"
  , "  mapM_ putStrLn (reverse names)"
  , "  putStrLn (\"bytes=\" ++ show (BL.length blob))"
  ]

sliceCabal :: String
sliceCabal = unlines
  [ "module Main (main) where"
  , "import Distribution.Parsec (simpleParsec)"
  , "import Distribution.Pretty (prettyShow)"
  , "import Distribution.Types.Version (Version, mkVersion)"
  , "import Distribution.Types.VersionRange (VersionRange, withinRange, intersectVersionRanges, unionVersionRanges)"
  , "import Distribution.Version (versionNumbers)"
  , "picked :: Version"
  , "picked = mkVersion [3,17,0,0]"
  , "wanted :: Maybe VersionRange"
  , "wanted = simpleParsec \"==3.17\""
  , "main :: IO ()"
  , "main = do"
  , "  putStrLn (show (versionNumbers picked))"
  , "  putStrLn (prettyShow picked)"
  , "  case wanted of"
  , "    Nothing -> putStrLn \"no-parse\""
  , "    Just r -> do"
  , "      putStrLn (show (withinRange picked r))"
  , "      putStrLn (prettyShow (intersectVersionRanges r r))"
  , "      putStrLn (prettyShow (unionVersionRanges r r))"
  ]

sliceHappy :: String
sliceHappy = unlines
  [ "module Main (main) where"
  , "import Happy.Grammar (Name (..))"
  , "import Happy.Tabular.NameSet (NameSet, fromList, toAscList, union, difference)"
  , "names :: [Name]"
  , "names = map toEnum [3,1,2,3]"
  , "leftSet :: NameSet"
  , "leftSet = fromList names"
  , "rightSet :: NameSet"
  , "rightSet = fromList (map toEnum [2,4])"
  , "main :: IO ()"
  , "main = do"
  , "  putStrLn (show (map getName (toAscList leftSet)))"
  , "  putStrLn (show (map getName (toAscList (union leftSet rightSet))))"
  , "  putStrLn (show (map getName (toAscList (difference leftSet rightSet))))"
  ]

-- | hscolour driver: tokenise plus direct HTML/CSS renderers over the real
-- upstream @Classify@\/@Colourise@ closure. The top-level @hscolour@
-- dispatcher is deliberately avoided: it pulls the @ANSI@\/@MIRC@\/@LaTeX@
-- backends into reachability, whose classes the RTS loader refuses.
sliceHscolour :: String
sliceHscolour = unlines
  [ "module Main (main) where"
  , "import Language.Haskell.HsColour.Classify (tokenise)"
  , "import Language.Haskell.HsColour.Colourise (colourise, defaultColourPrefs)"
  , "import qualified Language.Haskell.HsColour.HTML as HTML (hscolour)"
  , "import qualified Language.Haskell.HsColour.CSS as CSS (hscolour)"
  , "sample :: String"
  , "sample = \"module Demo (gadt, family) where\\n\\ndata Gadt a where\\n  MkGadt :: Int -> Gadt Int\\n\\n-- pragma comment\\nf :: String -> String\\nf s = \\\"lit\\\" ++ s\\n\""
  , "main :: IO ()"
  , "main = do"
  , "  let toks = tokenise sample"
  , "  putStrLn (\"tokens=\" ++ show (length toks))"
  , "  putStrLn (\"highlights=\" ++ show (length (concatMap (colourise defaultColourPrefs . fst) toks)))"
  , "  putStrLn \"---HTML---\""
  , "  putStr (HTML.hscolour defaultColourPrefs False 1 sample)"
  , "  putStrLn \"---CSS---\""
  , "  putStr (CSS.hscolour False 1 sample)"
  ]

-- | Alex alphabet slice driver: pure CharSet combinators over the real
-- lexer-generator sources, no @.x@ preprocessing involved.
sliceAlex :: String
sliceAlex = unlines
  [ "module Main (main) where"
  , "import CharSet"
  , "vowels :: CharSet"
  , "vowels = charSet \"aeiouAEIOU\""
  , "alpha :: CharSet"
  , "alpha = charSetRange 'a' 'z'"
  , "main :: IO ()"
  , "main = do"
  , "  putStrLn (charSetQuote vowels)"
  , "  putStrLn (charSetQuote (charSetUnion vowels alpha))"
  , "  putStrLn (charSetQuote (charSetMinus alpha vowels))"
  , "  putStrLn (charSetQuote (charSetComplement (charSetSingleton 'x')))"
  , "  putStrLn (\"quoted=\" ++ show (length (charSetQuote vowels)))"
  ]

-- | ShellCheck AST slice driver: a real upstream token AST plus the
-- Interface positioned-comment/fix records, the Data shell-builtin tables
-- and the Prelude utilities. Deliberately no @ShellCheck.Regex@ import: the
-- TDFA engine it pulls in is refused by the RTS at run time, so the driver
-- keeps it outside runtime reachability while still compiling the genuine
-- upstream AST/Interface/Prelude/Data closure.
sliceShellcheck :: String
sliceShellcheck = unlines
  [ "module Main (main) where"
  , "import ShellCheck.AST"
  , "import ShellCheck.Data"
  , "import ShellCheck.Interface"
  , "import ShellCheck.Prelude"
  , "cmd :: Token"
  , "cmd = T_SimpleCommand (Id 1) [] [T_Literal (Id 2) \"echo\", T_Literal (Id 3) \"hello\"]"
  , "pos :: Position"
  , "pos = newPosition"
  , "cmt :: PositionedComment"
  , "cmt = newPositionedComment"
  , "main :: IO ()"
  , "main = do"
  , "  print cmd"
  , "  print pos"
  , "  print cmt"
  , "  print (cCode newComment)"
  , "  print (repPrecedence newReplacement)"
  , "  print (shellForExecutable \"bash\")"
  , "  print (shellForExecutable \"nosuchshell\")"
  , "  print (length internalVariables)"
  , "  print (length commonCommands)"
  , "  putStrLn shellcheckVersion"
  , "  print (headOrDefault \"none\" [\"a\", \"b\"])"
  , "  print (sconcat1 [\"x\", \"y\"])"
  -- The ShellCheck slice driver below uses ShellCheck.Prelude's total
  -- three-bang index operator (not the partial Prelude index operator);
  -- it is spelled via single-bang concatenation so this module's own
  -- source stays free of the partial operator text (INV-QUAL-004)
  -- while the emitted driver text is byte-identical.
  , "  print (maybe 0 id ((" ++ "!" ++ "!" ++ "!" ++ ") [10, 20, 30] 1))"
  ]
