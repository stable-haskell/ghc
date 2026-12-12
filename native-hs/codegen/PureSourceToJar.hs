-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell fresh source-to-JAR compilation (Goal 0030 Step 9):
-- run the pinned native frontend over a fresh @Main.hs@, lower the
-- emitted @Main.jstg.json@ through 'EnvelopePackager.helloPackagedEnvelope'
-- and assemble the standalone executable with
-- 'ExecutableJarAssembler', with no Python, JDK, JVM or @jar@ call
-- on the compilation host. Only the frontend binary itself executes;
-- its child environment carries @PATH@ only (the pinned frontend
-- tools directory first, followed by the caller @PATH@), so the
-- pinned @clang@ always wins while any bare-name
-- @python@/@python3@/@java@/@javac@/@jar@ invocation still falls
-- through to the caller shims (the tools directory carries none of
-- those tools).
--
-- Only pinned boot packages (@base@, @bytestring@, @directory@,
-- @filepath@, @process@) plus the sibling pure modules are used.
-- The MSTG 3.0 pure JVM backend ('compilePureJvmBackend' plus
-- 'jvmLinkDrivenModules', over the 'MstgToJvmClass.jvmCompileModules'
-- bridge linker,) drives @.mstg@\/@.bmstg@\/@.jstg@ inputs
-- through the unified driver pipeline and links the driven
-- modules straight to an executable JAR, again with no host tool
-- on the path (see the static audit in
-- @MstgPhase0CutoverCheck@).
module PureSourceToJar
  ( PureSourceToJarSpec (..)
  , compileSourceToJarPureBytes
  , compileAstDocInMemoryPureBytes
  , PureEnvelopeToJarSpec (..)
  , compileSourcesViaModuleEnvelopePure
  , compileSourcesViaModuleEnvelopePureBytes
  , emitJstgForSourcesPure
  , emitJstgForSourcesWithPure
  , resolveSourcesAllowNoMainWith
  , compileJstgDocsViaModuleEnvelopePureBytes
  , compileJstgDocsWithBootCachePureBytes
  , compileInputsViaModuleEnvelopePureBytes
  , compileInputsWithBootCachePureBytes
  , hasPrivateRtsHeader
  , compileCompanionCSourcesPure
  , parseJstgStreamDocs
  , isValidHaskellModuleName
  , isHsInput
  , isJstgInput
  , isMstgInput
  , isBmstgInput
  , isClassInput
  , isJavaInput
  , isJarInput
  , isCabalInput
  , compileJavaSourcesPure
  , collectJarRowsPure
  , readPrebuiltClassRowsPure
  , classFileBinaryName
  , validateBinaryClassName
  , targetCppDefines
  , hasCppPragma
  , hasCppPragmaFor
  , unlitSource
  , unlitForLhs
  , unlitLiterate
  , parseJstgDocsPure
  , stageJstgDocsToEnvelopesPure
  , compileJstgDocsToEnvelopesPure
  , envelopesToClassRows
  , collectClassRowsPure
  , assembleLibraryEnvelopesPureBytes
  , assembleRowsWithBootCachePureBytes
  -- Wave 18 content-addressed artifact engine (W18-2a, INV-COMP-006).
  , jstgArtifactKey
  , moduleArtifactDiskPath
  , readModuleArtifactDisk
  , writeModuleArtifactDisk
  -- MSTG 3.0 Phase 0 unified driver pipeline (WO26, INV-COMP-006).
  , MstgDriverRequest (..)
  , defaultMstgDriverRequest
  , mstgRequestEngaged
  , MstgDrivenInput (..)
  , MstgDriveResult (..)
  , driveMstgLabeled
  -- MSTG 3.0 pure JVM backend (@--pure-jvm-backend@, INV-COMP-006).
  , pureJvmBackendFlag
  , PureJvmBackendLink (..)
  , compilePureJvmBackend
  , jvmLinkDrivenModules
  , resolvePureJvmEntry
  ) where

import qualified Data.ByteString as BS
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (chr, isAlphaNum, isDigit, isSpace, ord)
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, sort)
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import System.Info (os)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getTemporaryDirectory
  , listDirectory
  , makeAbsolute
  , removeDirectoryRecursive
  , removeFile
  , renameFile
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), replaceExtension, searchPathSeparator, takeDirectory, takeFileName, (<.>))
import System.IO (hClose, openTempFile)
import qualified System.Process as Process
import Jstg.Ast
  ( AstDoc (astModule, astUnit)
  , bootArchiveAstEnvelope
  , readAstDoc
  , readAstDocWithEnvelope
  )
import Jstg.Json (JVal (..), parseJson)
import JstgWriter (writeAstDocBytes)
import MstgAst
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , jvm25Profile
  )
import MstgBridge (toJstgDoc)
import MstgCodec (freezeBinary, freezeText, utf8ToString)
import MstgDriverPipeline
  ( DrivenModule (..)
  , DriverOptions (..)
  , InputFormat (..)
  , decodeDriverInput
  , defaultDriverOptions
  , drivenToJstg
  , resolvePasses
  , runDriverOpt
  )
import qualified Data.Map.Strict as Map
import JvmPureRtsGen (pureRtsClasses)
import MstgToJvmClass
  ( JvmProgram (..)
  , buildGlobals
  , compileOneModule
  , forkRunnerClasses
  , hsThreadClasses
  , hsXStackClasses
  , jvmAssembleJar
  , jvmMainClass
  , jvmMainClassName
  )
import MstgLint (LintError (..), lintModule)
import MstgOpt (MstgOptEnv (..), MstgToDo, defaultOptEnv, defaultPipeline, runMstgPipeline)
import EnvelopePackager
  ( PackagedEnvelope (..)
  , decodePackagedEnvelopeBytes
  , helloPackagedEnvelope
  , packageEnvelope
  )
import ExecutableJarAssembler
  ( ExecutableJarSpec (..)
  , PreloadedBootCache
  , assembleExecutableJarBytes
  , assembleExecutableJarCachedBytes
  , assembleExecutableJarPrunedBytes
  , assembleExecutableJarPrunedCachedBytes
  , assembleUserRowsJarBytes
  , assembleUserRowsJarCachedBytes
  , spliceExtraJarEntries
  )
import JarWriter
  ( ZipEntryRaw (..)
  , decodeNameBytes
  , encodeUtf8
  , readZipEntriesRaw
  )

-- | Inputs for one fresh source-to-JAR compilation. Paths are host
-- paths; hashes are carried into the envelope, never computed.
data PureSourceToJarSpec = PureSourceToJarSpec
  { pstjFrontendExe :: !FilePath
  -- ^ Pinned frontend binary (for example
  -- @.build/boot-archive/frontend/bin/ghc-jvm-frontend@).
  , pstjFrontendToolsDir :: !FilePath
  -- ^ Pinned frontend tools directory (read from
  -- @.build/boot-archive/frontend-tools-path.txt@, trimmed).
  , pstjBootArchiveJar :: !FilePath
  -- ^ Pinned boot-library archive.
  , pstjRtsClassesDir :: !FilePath
  -- ^ Compiled RTS classes directory.
  , pstjBcprovJar :: !FilePath
  -- ^ Pinned Bouncy Castle archive.
  , pstjNativeDir :: !(Maybe FilePath)
  -- ^ Optional native inputs.
  , pstjLicensesDir :: !(Maybe FilePath)
  -- ^ Optional license inputs.
  , pstjDocHash :: !String
  -- ^ 64-character lowercase hex document hash (carried).
  , pstjSrcHash :: !String
  -- ^ 64-character lowercase hex source hash (carried).
  } deriving (Show, Eq)

refuse :: String -> Either String a
refuse msg = Left ("pure source-to-jar: " ++ msg)

-- | Verify the caller-controlled inputs before any staging is
-- created: the source file exists, the frontend binary exists, and
-- the tools directory is non-empty and exists.
verifyInputs :: PureSourceToJarSpec -> FilePath -> IO (Either String ())
verifyInputs spec srcHs = do
  srcExists <- doesFileExist srcHs
  if not srcExists
    then return (refuse ("source file is missing: " ++ srcHs))
    else do
      exeExists <- doesFileExist (pstjFrontendExe spec)
      if not exeExists
        then return (refuse ("frontend binary is missing: " ++ pstjFrontendExe spec))
        else if null (pstjFrontendToolsDir spec)
          then return (refuse "frontend tools directory is empty")
          else do
            toolsExists <- doesDirectoryExist (pstjFrontendToolsDir spec)
            if not toolsExists
              then return (refuse ("frontend tools directory is missing: " ++ pstjFrontendToolsDir spec))
              else return (Right ())

-- | Create a fresh unique staging directory under the temporary
-- directory.
mintStage :: IO FilePath
mintStage = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "ghc-jvm-pure-src-stage"
  hClose handle
  removeFile path
  createDirectory path
  return path

-- | Remove a staging directory, ignoring cleanup errors.
cleanupStage :: FilePath -> IO ()
cleanupStage dir = do
  _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
  return ()

-- | Run the pinned frontend over @srcHs@ into @stageDir@ with a
-- @PATH@-only child environment (the pinned tools directory first,
-- then the caller @PATH@, so the pinned @clang@ wins over
-- @/usr/bin/clang@). Only @PATH@ is passed; @JAVA_HOME@,
-- @JDK_HOME@, @PYTHONHOME@ and @PYTHONPATH@ are stripped by
-- construction. The frontend runs with @cwd@ set to @stageDir@ over
-- the absolute source path, never the caller's working directory.
runFrontend :: PureSourceToJarSpec -> FilePath -> FilePath -> IO (Either String ())
runFrontend spec srcHs stageDir =
  case takeFileName srcHs of
    ('-' : _) -> return (refuse ("source file name must not start with '-': " ++ srcHs))
    _ -> do
      absResult <- try (makeAbsolute srcHs) :: IO (Either IOException FilePath)
      case absResult of
        Left err -> return (refuse ("cannot resolve source path: " ++ show err))
        Right absSrc -> do
          exeResult <- try (makeAbsolute (pstjFrontendExe spec)) :: IO (Either IOException FilePath)
          case exeResult of
            Left err -> return (refuse ("cannot resolve frontend path: " ++ show err))
            Right absExe -> do
              oldPath <- lookupEnv "PATH"
              let combined = case oldPath of
                    Just parent | not (null parent) -> pstjFrontendToolsDir spec ++ ":" ++ parent
                    _ -> pstjFrontendToolsDir spec
                  cp = (Process.proc
                          absExe
                          (["--jstg-out", stageDir, "-O1", "-no-link", "-outputdir", stageDir]
                            ++ targetCppDefines
                            ++ [absSrc]))
                    { Process.env = Just [("PATH", combined)]
                    , Process.cwd = Just stageDir
                    , Process.close_fds = True
                    }
              result <- try (Process.readCreateProcessWithExitCode cp "") ::
                IO (Either IOException (ExitCode, String, String))
              case result of
                Left err -> return (refuse ("frontend spawn failed: " ++ show err))
                Right (exitCode, _stdoutText, stderrText) -> case exitCode of
                  ExitSuccess -> return (Right ())
                  _ -> return (refuse ("frontend failed: " ++ stderrText))

-- | Read @Main.jstg.json@ from the stage directory and lower it to
-- a 'PackagedEnvelope' with the carried hashes. The read is strict
-- ('BS.readFile' plus strict UTF-8 validation), so no lazy I/O or
-- locale decoding exception can escape the 'try'.
readEnvelope :: PureSourceToJarSpec -> FilePath -> IO (Either String PackagedEnvelope)
readEnvelope spec stageDir = do
  let docPath = stageDir </> "Main.jstg.json"
  bytesResult <- try (BS.readFile docPath) :: IO (Either IOException BS.ByteString)
  case bytesResult of
    Left err -> return (refuse ("cannot read Main.jstg.json: " ++ show err))
    Right bytes -> case decodeNameBytes bytes of
      Left why -> return (refuse ("jstg document is not valid UTF-8: " ++ why))
      Right text -> case parseJson text of
        Left why -> return (refuse ("jstg parse refused: " ++ why))
        Right jval -> case readAstDoc jval of
          Left why -> return (refuse ("jstg document refused: " ++ why))
          Right doc -> case helloPackagedEnvelope (pstjDocHash spec) (pstjSrcHash spec) doc of
            Left why -> return (Left ("pure source-to-jar: envelope refused: " ++ why))
            Right env -> return (Right env)

-- | The standalone assembly inputs for one compiled envelope: the
-- entry is @Main.main@ (the @:Main.main@ identity the launcher
-- enforces).
toAssembleSpec :: PureSourceToJarSpec -> PackagedEnvelope -> ExecutableJarSpec
toAssembleSpec spec env = ExecutableJarSpec
  { ejsBootArchiveJar = pstjBootArchiveJar spec
  , ejsEnvelopes = [env]
  , ejsEntryModuleName = "Main"
  , ejsEntrySymbol = "main"
  , ejsRtsClassesDir = pstjRtsClassesDir spec
  , ejsBcprovJar = pstjBcprovJar spec
  , ejsNativeDir = pstjNativeDir spec
  , ejsLicensesDir = pstjLicensesDir spec
  }

-- | Compile @srcHs@ to standalone executable JAR bytes in a fresh
-- staging directory that is removed unconditionally.
compileSourceToJarPureBytes :: PureSourceToJarSpec -> FilePath -> IO (Either String BS.ByteString)
compileSourceToJarPureBytes spec srcHs = do
  pre <- verifyInputs spec srcHs
  case pre of
    Left why -> return (Left why)
    Right _ -> bracket mintStage cleanupStage $ \stageDir -> do
      frontendResult <- runFrontend spec srcHs stageDir
      case frontendResult of
        Left why -> return (Left why)
        Right _ -> do
          envelopeResult <- readEnvelope spec stageDir
          case envelopeResult of
            Left why -> return (Left why)
            Right env -> assembleExecutableJarBytes (toAssembleSpec spec env)

-- | Lower an already-parsed 'AstDoc' directly in memory through
-- 'helloPackagedEnvelope' and assemble the standalone executable JAR
-- bytes with zero intermediate @.jstg.json@ or @.env.json@ disk
-- writes and zero @module-envelope@ subprocess spawns (Goal 0032
-- H1/H3). When @Just cache@ is provided, boot-archive assembly runs
-- purely in memory as well.
compileAstDocInMemoryPureBytes
  :: PureSourceToJarSpec
  -> Maybe PreloadedBootCache
  -> AstDoc
  -> IO (Either String BS.ByteString)
compileAstDocInMemoryPureBytes spec mCache doc =
  case helloPackagedEnvelope (pstjDocHash spec) (pstjSrcHash spec) doc of
    Left why -> return (Left ("pure source-to-jar: envelope refused: " ++ why))
    Right env ->
      let jarSpec = toAssembleSpec spec env
      in case mCache of
        Just cache -> return (assembleExecutableJarCachedBytes cache jarSpec)
        Nothing -> assembleExecutableJarBytes jarSpec

-- ------------------------------------------------------------ envelope route

-- | Inputs for the bound-corpus envelope route: the pinned frontend
-- plus the pinned module-envelope producer and hashes, assembling a
-- standalone executable with no Python, JDK, JVM or @jar@ call on
-- the compilation host.
data PureEnvelopeToJarSpec = PureEnvelopeToJarSpec
  { petjFrontendExe :: !FilePath
  , petjFrontendToolsDir :: !FilePath
  , petjModuleEnvelopeExe :: !FilePath
  , petjSha256SumExe :: !FilePath
  , petjBootArchiveJar :: !FilePath
  , petjBootLinksStoredJar :: !(Maybe FilePath)
  , petjRtsClassesDir :: !FilePath
  , petjBcprovJar :: !FilePath
  , petjNativeDir :: !(Maybe FilePath)
  , petjLicensesDir :: !(Maybe FilePath)
  , petjPrune :: !Bool
  , petjIncludeDirs :: ![FilePath]
  , petjOptLevel :: !String
  , petjExtraFrontendArgs :: ![String]
  } deriving (Show, Eq)

-- | The target CPP predicates for @jvm-unknown-java25@
-- (@UNIFIED-DESIGN.md@ §1): every frontend invocation carries
-- @-Djvm_HOST_ARCH=1@ and @-Djava25_HOST_OS=1@, and @-Djvm_HOST_OS@
-- is never defined by the driver.
targetCppDefines :: [String]
targetCppDefines = ["-Djvm_HOST_ARCH=1", "-Djava25_HOST_OS=1"]

-- | Input classifiers for the unified driver phase table
-- (@UNIFIED-DESIGN.md@ §3): Haskell sources start at the frontend,
-- JSTG documents (or stdin @-@) start at @Jstg@, and @.class@ files
-- start at @JarLink@.
isHsInput :: FilePath -> Bool
isHsInput p = ".hs" `isSuffixOf` p || ".lhs" `isSuffixOf` p

-- | Whether a path is a JSTG phase input (@.jstg@ or the compound
-- @.jstg.json@ suffix, which must be recognized as JSTG rather than
-- as @.json@ of unknown type).
isJstgInput :: FilePath -> Bool
isJstgInput p = ".jstg.json" `isSuffixOf` p || ".jstg" `isSuffixOf` p

-- | Whether a path is an MSTG text phase input (@.mstg@, the canonical
-- S-expression wire spelling).
isMstgInput :: FilePath -> Bool
isMstgInput p = ".mstg" `isSuffixOf` p

-- | Whether a path is an MSTG binary phase input (@.bmstg@). The
-- @.bmstg@ suffix does not end in @.mstg@ (the dot differs), so there
-- is no ordering hazard with 'isMstgInput'.
isBmstgInput :: FilePath -> Bool
isBmstgInput p = ".bmstg" `isSuffixOf` p

-- | Whether a path is a Class phase product input.
isClassInput :: FilePath -> Bool
isClassInput p = ".class" `isSuffixOf` p

-- | Whether a path is a Java source input, compiled for the target
-- VM with @javac --release <jvm-target>@ before the JAR link.
isJavaInput :: FilePath -> Bool
isJavaInput p = ".java" `isSuffixOf` p

-- | Whether a path is a prebuilt Java archive input: its entries
-- (except the manifest the assembler regenerates) merge into the
-- linked JAR, and its path joins the @javac@ classpath.
isJarInput :: FilePath -> Bool
isJarInput p = ".jar" `isSuffixOf` p

-- | Whether a path is a Cabal package description carrying
-- @jvm-sources:@ entries (resolved by 'CabalJvmSources').
isCabalInput :: FilePath -> Bool
isCabalInput p = ".cabal" `isSuffixOf` p

-- | Whether a Haskell source enables CPP itself through a
-- @{-# LANGUAGE CPP #-}@ pragma (single-line form; multi-line
-- pragmas need an explicit @-cpp@). Bird tracks are stripped first
-- when the source is literate Haskell.
hasCppPragma :: FilePath -> String -> Bool
hasCppPragma path content = hasCppPragmaFor (".lhs" `isSuffixOf` path) content

-- | 'hasCppPragma' with an explicit literate flag, for @-x lhs@
-- inputs whose file name does not end in @.lhs@.
hasCppPragmaFor :: Bool -> String -> Bool
hasCppPragmaFor isLhs content = any isCppLine (lines content)
  where
    isCppLine line =
      let stripped = dropWhile isSpace (stripBirdLine line)
      in "{-#" `isPrefixOf` stripped
        && "LANGUAGE" `isInfixOf` stripped
        && "CPP" `isInfixOf` stripped
        && "#-}" `isInfixOf` stripped
    stripBirdLine line
      | isLhs = case line of
          ('>' : ' ' : cs) -> cs
          ('>' : cs) -> cs
          cs -> cs
      | otherwise = line

-- | Strip literate markup, keeping line numbers stable: bird tracks
-- lose their @>@ marker, @\\begin{code}@ blocks pass through
-- verbatim, and everything else becomes blank. Plain @.hs@ content
-- passes through unchanged.
unlitSource :: FilePath -> String -> String
unlitSource path content
  | not (".lhs" `isSuffixOf` path) = content
  | otherwise = unlitLiterate content

-- | 'unlitSource' with an explicit literate decision, for @-x lhs@
-- inputs whose file name does not end in @.lhs@.
unlitForLhs :: Bool -> String -> String
unlitForLhs isLhs content
  | not isLhs = content
  | otherwise = unlitLiterate content

-- | Strip literate markup unconditionally.
unlitLiterate :: String -> String
unlitLiterate content = unlines (go False (lines content))
  where
    isDelim tag s =
      tag `isPrefixOf` s
        && case dropWhile isSpace (drop (length tag) s) of
          "" -> True
          ('%' : _) -> True
          _ -> False
    isBeginCode line = isDelim "\\begin{code}" (dropWhile isSpace line)
    isEndCode line = isDelim "\\end{code}" (dropWhile isSpace line)
    go _ [] = []
    go inside (line : rest)
      | not inside && isBeginCode line = "" : go True rest
      | inside && isEndCode line = "" : go False rest
      | inside = line : go True rest
      | otherwise = case line of
          ('>' : ' ' : cs) -> cs : go False rest
          ('>' : cs) -> cs : go False rest
          _ -> "" : go False rest

-- | Verify every caller-controlled input before any staging is
-- created: all source files exist, every tool path exists, and the
-- tools directory is non-empty.
verifyEnvelopeInputs :: PureEnvelopeToJarSpec -> [FilePath] -> IO (Either String ())
verifyEnvelopeInputs spec sources = do
  if petjOptLevel spec `notElem` ["-O0", "-O1", "-O2"]
    then return (Left ("pure envelope-to-jar: unsupported optimization flag: " ++ petjOptLevel spec))
    else do
      case sources of
        [] -> return (refuse "no source files given")
        _ -> do
          missing <- forM sources $ \src -> do
            exists <- doesFileExist src
            return (if exists then Nothing else Just src)
          case [src | Just src <- missing] of
            (bad : _) -> return (refuse ("source file is missing: " ++ bad))
            [] -> do
              exeExists <- doesFileExist (petjFrontendExe spec)
              if not exeExists
                then return (refuse ("frontend binary is missing: " ++ petjFrontendExe spec))
                else if null (petjFrontendToolsDir spec)
                  then return (refuse "frontend tools directory is empty")
                  else do
                    toolsExists <- doesDirectoryExist (petjFrontendToolsDir spec)
                    if not toolsExists
                      then return (refuse ("frontend tools directory is missing: " ++ petjFrontendToolsDir spec))
                      else do
                        envExists <- doesFileExist (petjModuleEnvelopeExe spec)
                        if not envExists
                          then return (refuse ("module-envelope binary is missing: " ++ petjModuleEnvelopeExe spec))
                          else do
                            shaExists <- doesFileExist (petjSha256SumExe spec)
                            if not shaExists
                              then return (refuse ("sha256sum tool is missing: " ++ petjSha256SumExe spec))
                              else do
                                bootExists <- doesFileExist (petjBootArchiveJar spec)
                                if not bootExists
                                  then return (refuse ("boot archive is missing: " ++ petjBootArchiveJar spec))
                                  else case (petjPrune spec, petjBootLinksStoredJar spec) of
                                    (True, Nothing) ->
                                      return (refuse "prune needs the boot links stored archive")
                                    (True, Just stored) -> do
                                      storedExists <- doesFileExist stored
                                      if not storedExists
                                        then return (refuse ("boot links stored archive is missing: " ++ stored))
                                        else checkDirs
                                    _ -> checkDirs
  where
    checkDirs :: IO (Either String ())
    checkDirs = do
      rtsExists <- doesDirectoryExist (petjRtsClassesDir spec)
      if not rtsExists
        then return (refuse ("rts dir is missing: " ++ petjRtsClassesDir spec))
        else do
          bcExists <- doesFileExist (petjBcprovJar spec)
          if not bcExists
            then return (refuse ("bcprov jar is missing: " ++ petjBcprovJar spec))
            else do
              nativeOk <- checkMaybeDir (petjNativeDir spec) "native dir is missing: "
              case nativeOk of
                Left why -> return (Left why)
                Right _ -> do
                  licOk <- checkMaybeDir (petjLicensesDir spec) "licenses dir is missing: "
                  case licOk of
                    Left why -> return (Left why)
                    Right _ -> checkIncludes (petjIncludeDirs spec)
    checkMaybeDir :: Maybe FilePath -> String -> IO (Either String ())
    checkMaybeDir Nothing _ = return (Right ())
    checkMaybeDir (Just dir) prefix = do
      exists <- doesDirectoryExist dir
      if exists
        then return (Right ())
        else return (refuse (prefix ++ dir))
    checkIncludes :: [FilePath] -> IO (Either String ())
    checkIncludes [] = return (Right ())
    checkIncludes (dir : rest) = do
      exists <- doesDirectoryExist dir
      if not exists
        then return (refuse ("include dir is missing: " ++ dir))
        else checkIncludes rest

-- | Parse the module header of one source file: @module \<ModName\>@
-- gives @\<ModName\>.jstg.json@, defaulting to @Main.jstg.json@ when
-- the header names @Main@ or is omitted. This matches
-- @CatchStmNativeMain.hs -> Main.jstg.json@ and
-- @CatchStmEntry.hs -> CatchStmEntry.jstg.json@.
moduleNameOfSource :: String -> String
moduleNameOfSource content = case findModule (lines content) of
  Just name -> name
  Nothing -> "Main"
  where
    findModule :: [String] -> Maybe String
    findModule [] = Nothing
    findModule (line : rest) =
      let stripped = dropWhile isSpace (stripBird line)
      in case stripPrefixWord "module" stripped of
        Just after -> Just (takeWhile isModChar (dropWhile isSpace after))
        Nothing -> findModule rest
    -- | A literate bird track (@> module Foo where@) names the module
    -- exactly as the plain header does once the track is stripped.
    stripBird :: String -> String
    stripBird ('>' : ' ' : cs) = cs
    stripBird ('>' : cs) = cs
    stripBird cs = cs
    stripPrefixWord :: String -> String -> Maybe String
    stripPrefixWord prefix text =
      case splitAt (length prefix) text of
        (word, after)
          | word == prefix, afterIsSep after -> Just after
        _ -> Nothing
    afterIsSep :: String -> Bool
    afterIsSep [] = True
    afterIsSep (c : _) = isSpace c
    isModChar c = isAlphaNum c || c == '_' || c == '\'' || c == '.'

-- | Strict Haskell module name validation (Fable B1): @True@ only
-- for dot-separated segments that each start with an uppercase letter
-- and continue with letters, digits, @_@ or @'@. Empty names, leading
-- / trailing / consecutive dots, @/@, backslash, NUL and @..@ all
-- refuse, so a JSTG document module name can never become a path
-- traversal or absolute file path.
isValidHaskellModuleName :: String -> Bool
isValidHaskellModuleName [] = False
isValidHaskellModuleName name
  | '/' `elem` name = False
  | '\\' `elem` name = False
  | '\0' `elem` name = False
  | ".." `isInfixOf` name = False
  | otherwise = case splitDots name of
      [] -> False
      segs -> not (any null segs) && all validSeg segs
  where
    splitDots :: String -> [String]
    splitDots s = case break (== '.') s of
      (seg, []) -> [seg]
      (seg, _ : rest) -> seg : splitDots rest
    validSeg :: String -> Bool
    validSeg [] = False
    validSeg (c : cs) = c >= 'A' && c <= 'Z' && all isValidModChar cs
    isValidModChar :: Char -> Bool
    isValidModChar ch =
      (ch >= 'a' && ch <= 'z')
        || (ch >= 'A' && ch <= 'Z')
        || (ch >= '0' && ch <= '9')
        || ch == '_'
        || ch == '\''

-- | A JSTG unit name is valid when it carries no path separator, NUL
-- or @..@ parent reference (Fable B1).
isValidUnitName :: String -> Bool
isValidUnitName unit =
  not ('/' `elem` unit || '\\' `elem` unit || '\0' `elem` unit || ".." `isInfixOf` unit)

-- | Strip one leading @"pure source-to-jar: "@ prefix so the JSTG
-- entry points never double it (Fable B2): neither
-- @"pure jstg-emit: pure source-to-jar: ..."@ nor
-- @"pure jstg-to-jar: pure source-to-jar: ..."@ can escape.
stripSourcePrefix :: String -> String
stripSourcePrefix s = case splitAt (length p1) s of
  (pre, rest) | pre == p1 -> rest
  _ -> case splitAt (length p2) s of
    (pre2, rest2) | pre2 == p2 -> rest2
    _ -> s
  where
    p1 = "pure source-to-jar: "
    p2 = "pure envelope-to-jar: "

-- Note [HsCodegenCompileSpeed linear module checks]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Multi-module compilations validate hundreds of module names for
-- duplicates ('resolveSourcesAllowNoMainWith', 'parseJstgDocsPure',
-- 'driveMstgLabeled', 'compilePureJvmBackend') and deduplicate the
-- @javac@ classpath ('compileJavaSourcesPure'). The naive
-- quadratic 'nub' scan compares every pair of names; instead the
-- duplicate tests run through a 'Set' in @O(n log n)@ and
-- classpath deduplication keeps first-occurrence order through a
-- membership-checking fold, both with identical refusal semantics:
-- the same inputs are accepted, the same duplicates refused.
-- See Note [HsCodegenCompileSpeed linear module checks] at
-- 'hasNoDupModules' and 'dedupPreserveOrder'.
--
-- | True when a module-name list carries no duplicates: the
-- 'Set'-backed duplicate test shared by every multi-module entry
-- point (See Note [HsCodegenCompileSpeed linear module checks]).
hasNoDupModules :: [String] -> Bool
hasNoDupModules mods = Set.size (Set.fromList mods) == length mods

-- | Deduplicate while keeping first-occurrence order (for ordered
-- inputs such as classpaths where position is significant).
-- See Note [HsCodegenCompileSpeed linear module checks].
dedupPreserveOrder :: Ord a => [a] -> [a]
dedupPreserveOrder = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Resolve each source file to @(absSource, modName, docPath)@,
-- refusing duplicate module names but NOT requiring an entry module
-- @Main@ (Fable B2): library-only @--jstg-out@ emission and mixed
-- @.hs@ + @.jstg.json@ compilation combine the helper JSTG with the
-- @Main@ document afterwards. Literate @.lhs@ sources are unliterated
-- into the owned stage directory (the frontend's oracle GHC ships no
-- @unlit@), so the frontend always compiles plain Haskell; the
-- document name still comes from the module header. The read is
-- strict ('BS.readFile' plus strict UTF-8 validation), so no lazy
-- I/O or locale decoding exception can escape the 'try'.
resolveSourcesAllowNoMain :: FilePath -> [FilePath] -> IO (Either String [(FilePath, String, FilePath)])
resolveSourcesAllowNoMain stageDir sources =
  resolveSourcesAllowNoMainWith stageDir [(src, ".lhs" `isSuffixOf` src) | src <- sources]

-- | 'resolveSourcesAllowNoMain' with an explicit literate flag per
-- source, for @-x lhs@ inputs whose file name does not end in
-- @.lhs@: literate sources are unliterated into the owned stage
-- directory under a @.hs@ name, so the frontend always compiles
-- plain Haskell.
resolveSourcesAllowNoMainWith :: FilePath -> [(FilePath, Bool)] -> IO (Either String [(FilePath, String, FilePath)])
resolveSourcesAllowNoMainWith stageDir sources = do
  triples <- forM sources $ \(src, isLhs) -> do
    absResult <- try (makeAbsolute src) :: IO (Either IOException FilePath)
    case absResult of
      Left err -> return (Left ("cannot resolve source path: " ++ show err) :: Either String (FilePath, String, FilePath))
      Right absSrc -> do
        bytesResult <- try (BS.readFile absSrc) :: IO (Either IOException BS.ByteString)
        case bytesResult of
          Left err -> return (Left ("cannot read source file: " ++ show err) :: Either String (FilePath, String, FilePath))
          Right bytes -> case decodeNameBytes bytes of
            Left why -> return (Left ("source file is not valid UTF-8: " ++ absSrc ++ ": " ++ why) :: Either String (FilePath, String, FilePath))
            Right content -> do
              let rawMod = moduleNameOfSource content
                  modName = if null rawMod then "Main" else takeWhile (/= '.') rawMod
                  docPath = stageDir </> modName <.> "jstg.json"
              case isLhs of
                False -> return (Right (absSrc, modName, docPath))
                True -> do
                  let unlitPath = stageDir </> modName <.> "unlit.hs"
                  writeResult <- try (writeFile unlitPath (unlitForLhs True content)) :: IO (Either IOException ())
                  case writeResult of
                    Left err -> return (Left ("cannot stage unliterated source: " ++ show err) :: Either String (FilePath, String, FilePath))
                    Right _ -> return (Right (unlitPath, modName, docPath))
  case sequence triples of
    Left why -> return (Left ("pure envelope-to-jar: " ++ why))
    Right resolved -> do
      let mods = [modName | (_, modName, _) <- resolved]
      -- See Note [HsCodegenCompileSpeed linear module checks].
      case hasNoDupModules mods of
        True -> return (Right resolved)
        False -> return (refuse "duplicate module across source files")

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): module-list triage
-- on this path was audited. Duplicate tests already run through the
-- 'Set'-backed 'hasNoDupModules' and order-preserving
-- 'dedupPreserveOrder' (single pass each); entry-module presence below
-- short-circuits with 'any' instead of materialising a name list per
-- query, so no pass allocates a throwaway list. Every other scan tests
-- fixed name/byte spellings only.
-- See Note [B3 Codegen Atoms Perf].

-- | Resolve each source file to @(absSource, modName, docPath)@,
-- refusing duplicate module names and a missing entry module
-- @Main@. The read is strict ('BS.readFile' plus strict UTF-8
-- validation), so no lazy I/O or locale decoding exception can escape
-- the 'try'.
resolveSources :: FilePath -> [FilePath] -> IO (Either String [(FilePath, String, FilePath)])
resolveSources stageDir sources = do
  result <- resolveSourcesAllowNoMain stageDir sources
  case result of
    Left why -> return (Left why)
    Right resolved -> do
      -- See Note [B3 Codegen Atoms Perf]: short-circuit, no name list.
      case any (\(_, modName, _) -> modName == "Main") resolved of
        True -> return (Right resolved)
        False -> return (refuse "entry module Main is missing among the sources")

-- | Run the pinned frontend over all absolute sources into
-- @stageDir@ with a @PATH@-only child environment.
runEnvelopeFrontend
  :: PureEnvelopeToJarSpec -> [FilePath] -> [FilePath] -> FilePath -> IO (Either String ())
runEnvelopeFrontend spec absSources absIncludes stageDir =
  case filter isDash absSources of
    (bad : _) -> return (refuse ("source file name must not start with '-': " ++ bad))
    [] -> do
      exeResult <- try (makeAbsolute (petjFrontendExe spec)) :: IO (Either IOException FilePath)
      case exeResult of
        Left err -> return (refuse ("cannot resolve frontend path: " ++ show err))
        Right absExe -> do
          oldPath <- lookupEnv "PATH"
          let combined = case oldPath of
                Just parent | not (null parent) -> petjFrontendToolsDir spec ++ ":" ++ parent
                _ -> petjFrontendToolsDir spec
              args =
                ["--jstg-out", stageDir, petjOptLevel spec, "-no-link", "-outputdir", stageDir]
                  ++ ["-i" ++ dir | dir <- absIncludes]
                  ++ petjExtraFrontendArgs spec
                  ++ targetCppDefines
                  ++ absSources
              cp = (Process.proc absExe args)
                { Process.env = Just [("PATH", combined)]
                , Process.cwd = Just stageDir
                , Process.close_fds = True
                }
          result <- try (Process.readCreateProcessWithExitCode cp "") ::
            IO (Either IOException (ExitCode, String, String))
          case result of
            Left err -> return (refuse ("frontend spawn failed: " ++ show err))
            Right (exitCode, _stdoutText, stderrText) -> case exitCode of
              ExitSuccess -> return (Right ())
              _ -> return (refuse ("frontend failed: " ++ stderrText))
  where
    isDash :: FilePath -> Bool
    isDash src = case takeFileName src of
      ('-' : _) -> True
      _ -> False

-- | The exact bytes of
-- @tests/e2e/fixtures-finished-method/hello-main.jstg.json@: the entry
-- document staged when no user triple carries @:Main@, so entry-less
-- helper sets take the helper route behind this entry. The literal is
-- printable ASCII by construction (only @\"@ and @\\@ are escaped).
syntheticEntryJstgText :: String
syntheticEntryJstgText =
  "{\"bindings\":[{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"$trModule2\",\"ns\":\"v\",\"unit\":\"main\"},\"reps" ++
  "\":[\"addr\"]},\"bytes\":\"4d61696e\",\"kind\":\"string\"},{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"$trModul" ++
  "e4\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"addr\"]},\"bytes\":\"6d61696e\",\"kind\":\"string\"},{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"bindin" ++
  "g\",\"module\":\"Main\",\"name\":\"main3\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"addr\"]},\"bytes\":\"48656c6c6f204a564d21\",\"kind\":\"string\"},{\"binds" ++
  "\":[{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main2\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]}," ++
  "\"rhs\":{\"args\":[],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main3\",\"ns\":\"v\",\"unit\":\"main\"}}],\"e\":\"app\"" ++
  ",\"fun\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.CString\",\"name\":\"unpackCString#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}},\"ccs\":\"caf\",\"free" ++
  "\":[],\"kind\":\"closure\",\"type_reps\":[\"lifted\"],\"update\":\"updatable\"}}],\"kind\":\"bind\",\"rec\":false},{\"binds\":[{\"binder\":{\"exported\":true,\"" ++
  "id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main1\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"id\":{\"entity" ++
  "\":\"binding\",\"name\":\"void\",\"ns\":\"v\",\"ord\":0},\"reps\":[]}],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.IO.Handle." ++
  "FD\",\"name\":\"stdout\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}},{\"var\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main2\",\"ns\":\"v\",\"unit\":" ++
  "\"main\"}},{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Types\",\"name\":\"True\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}},{\"var\":{\"entity\":\"" ++
  "binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\"" ++
  ":\"GHC.Internal.IO.Handle.Text\",\"name\":\"hPutStr2\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"type_re" ++
  "ps\":[\"lifted\"],\"update\":\"reentrant\"}}],\"kind\":\"bind\",\"rec\":false},{\"binds\":[{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"modul" ++
  "e\":\"Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"id\":{\"entity\":\"binding\",\"name\":\"void\",\"ns" ++
  "\":\"v\",\"ord\":0},\"reps\":[]}],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\"" ++
  ":\"ghc-internal\"}}],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main1\",\"ns\":\"v\",\"unit\":\"main\"}},\"ccs\":\"dont-care\"" ++
  ",\"free\":[],\"kind\":\"closure\",\"type_reps\":[\"lifted\"],\"update\":\"reentrant\"}}],\"kind\":\"bind\",\"rec\":false},{\"binds\":[{\"binder\":{\"exported\":" ++
  "true,\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main4\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"id\":{\"" ++
  "entity\":\"binding\",\"name\":\"void\",\"ns\":\"v\",\"ord\":0},\"reps\":[]}],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":" ++
  "\"main1\",\"ns\":\"v\",\"unit\":\"main\"}},{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-inte" ++
  "rnal\"}}],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.TopHandler\",\"name\":\"runMainIO1\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}," ++
  "\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"type_reps\":[\"lifted\"],\"update\":\"reentrant\"}}],\"kind\":\"bind\",\"rec\":false},{\"binds\":[{\"bi" ++
  "nder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{" ++
  "\"args\":[{\"id\":{\"entity\":\"binding\",\"name\":\"void\",\"ns\":\"v\",\"ord\":0},\"reps\":[]}],\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module" ++
  "\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\"" ++
  ":\"main4\",\"ns\":\"v\",\"unit\":\"main\"}},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"type_reps\":[\"lifted\"],\"update\":\"reentrant\"}}],\"kind" ++
  "\":\"bind\",\"rec\":false},{\"binds\":[{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"$trModule3\",\"ns\":\"v\",\"" ++
  "unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"$trModule4\",\"ns\":\"v\",\"unit\":\"" ++
  "main\"}}],\"ccs\":\"dont-care\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"TrNameS\",\"ns\":\"d\",\"unit\":\"ghc-internal" ++
  "\"},\"kind\":\"con\"}}],\"kind\":\"bind\",\"rec\":false},{\"binds\":[{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":" ++
  "\"$trModule1\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"$trModu" ++
  "le2\",\"ns\":\"v\",\"unit\":\"main\"}}],\"ccs\":\"dont-care\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"TrNameS\",\"ns\":" ++
  "\"d\",\"unit\":\"ghc-internal\"},\"kind\":\"con\"}}],\"kind\":\"bind\",\"rec\":false},{\"binds\":[{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\"," ++
  "\"module\":\"Main\",\"name\":\"$trModule\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\"" ++
  ":\"Main\",\"name\":\"$trModule3\",\"ns\":\"v\",\"unit\":\"main\"}},{\"var\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"$trModule1\",\"ns\":\"v\",\"u" ++
  "nit\":\"main\"}}],\"ccs\":\"dont-care\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"Module\",\"ns\":\"d\",\"unit\":\"ghc-in" ++
  "ternal\"},\"kind\":\"con\"}}],\"kind\":\"bind\",\"rec\":false}],\"constructors\":[{\"field_reps\":[\"lifted\",\"lifted\"],\"id\":{\"entity\":\"constructor\",\"m" ++
  "odule\":\"GHC.Internal.Types\",\"name\":\"Module\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"rep_arity\":2,\"tag\":1,\"tycon\":{\"entity\":\"tycon\",\"module\":" ++
  "\"GHC.Internal.Types\",\"name\":\"Module\",\"ns\":\"t\",\"unit\":\"ghc-internal\"}},{\"field_reps\":[\"addr\"],\"id\":{\"entity\":\"constructor\",\"module\":\"G" ++
  "HC.Internal.Types\",\"name\":\"TrNameS\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"rep_arity\":1,\"tag\":1,\"tycon\":{\"entity\":\"tycon\",\"module\":\"GHC.Inte" ++
  "rnal.Types\",\"name\":\"TrName\",\"ns\":\"t\",\"unit\":\"ghc-internal\"}},{\"field_reps\":[],\"id\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types" ++
  "\",\"name\":\"True\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"rep_arity\":0,\"tag\":2,\"tycon\":{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name" ++
  "\":\"Bool\",\"ns\":\"t\",\"unit\":\"ghc-internal\"}}],\"externals\":[{\"arity\":1,\"details\":\"other\",\"id\":{\"entity\":\"binding\",\"module\":\"GHC.Internal" ++
  ".CString\",\"name\":\"unpackCString#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"},\"lf\":\"function\",\"reps\":[\"lifted\"]},{\"arity\":0,\"details\":\"other\",\"i" ++
  "d\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.IO.Handle.FD\",\"name\":\"stdout\",\"ns\":\"v\",\"unit\":\"ghc-internal\"},\"lf\":\"thunk\",\"reps\":[\"li" ++
  "fted\"]},{\"arity\":4,\"details\":\"other\",\"id\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.IO.Handle.Text\",\"name\":\"hPutStr2\",\"ns\":\"v\",\"unit" ++
  "\":\"ghc-internal\"},\"lf\":\"function\",\"reps\":[\"lifted\"]},{\"arity\":0,\"details\":\"other\",\"id\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim" ++
  "\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"},\"lf\":\"absent\",\"reps\":[]},{\"arity\":2,\"details\":\"other\",\"id\":{\"entity\":\"binding\"," ++
  "\"module\":\"GHC.Internal.TopHandler\",\"name\":\"runMainIO1\",\"ns\":\"v\",\"unit\":\"ghc-internal\"},\"lf\":\"function\",\"reps\":[\"lifted\"]},{\"arity\":0," ++
  "\"details\":\"con-worker\",\"id\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Types\",\"name\":\"True\",\"ns\":\"v\",\"unit\":\"ghc-internal\"},\"lf\":\"c" ++
  "onstructor\",\"reps\":[\"lifted\"]}],\"format\":\"jstg\",\"interface\":{\"hash\":\"f31ca14d7c443b3def3cf5e71fb9af76\",\"imports\":[]},\"module\":{\"name\":\"Mai" ++
  "n\",\"unit\":\"main\"},\"opt\":\"-O1\",\"opt_flags\":[\"Opt_AutoLinkPackages\",\"Opt_CSE\",\"Opt_CallArity\",\"Opt_CaseFolding\",\"Opt_CaseMerge\",\"Opt_CfgBloc" ++
  "klayout\",\"Opt_CmmControlFlow\",\"Opt_CmmElimCommonBlocks\",\"Opt_CmmSink\",\"Opt_CmmStaticPred\",\"Opt_CompactUnwind\",\"Opt_CoreConstantFolding\",\"Opt_CprAn" ++
  "al\",\"Opt_CrossModuleSpecialise\",\"Opt_DiagnosticsShowCaret\",\"Opt_DoCleverArgEtaExpansion\",\"Opt_DoEtaReduction\",\"Opt_DoLambdaEtaExpansion\",\"Opt_DumpWi" ++
  "thWays\",\"Opt_EmbedManifest\",\"Opt_EnableRewriteRules\",\"Opt_Exitification\",\"Opt_ExternalDynamicRefs\",\"Opt_FamAppCache\",\"Opt_FloatIn\",\"Opt_ForceRecom" ++
  "p\",\"Opt_FullLaziness\",\"Opt_GenManifest\",\"Opt_GhciDoLoadTargets\",\"Opt_GhciHistory\",\"Opt_GhciSandbox\",\"Opt_HelpfulErrors\",\"Opt_IgnoreAsserts\",\"Opt" ++
  "_InlineGenerics\",\"Opt_KeepHiFiles\",\"Opt_KeepOFiles\",\"Opt_LocalFloatOut\",\"Opt_LocalFloatOutTopLevel\",\"Opt_Loopification\",\"Opt_NumConstantFolding\",\"" ++
  "Opt_OmitYields\",\"Opt_PIC\",\"Opt_PrintBindContents\",\"Opt_ProfCountEntries\",\"Opt_ProfManualCcs\",\"Opt_RPath\",\"Opt_SharedImplib\",\"Opt_ShowErrorContext" ++
  "\",\"Opt_ShowHoleConstraints\",\"Opt_ShowMatchesOfHoleFits\",\"Opt_ShowProvOfHoleFits\",\"Opt_ShowTypeAppOfHoleFits\",\"Opt_ShowTypeOfHoleFits\",\"Opt_ShowValid" ++
  "HoleFits\",\"Opt_SimplPreInlining\",\"Opt_SolveConstantDicts\",\"Opt_SortBySizeHoleFits\",\"Opt_SortValidHoleFits\",\"Opt_SpecEval\",\"Opt_Specialise\",\"Opt_Sp" ++
  "ecialiseIncoherents\",\"Opt_StgCSE\",\"Opt_Strictness\",\"Opt_SuppressStgReps\",\"Opt_UnboxSmallStrictFields\",\"Opt_UnoptimizedCoreForInterpreter\",\"Opt_Versi" ++
  "onMacros\",\"Opt_WorkerWrapper\",\"Opt_WriteSelfRecompInfo\"],\"producer\":{\"frontend\":\"ghc-jvm-frontend 0.1\",\"ghc\":\"9.14\"},\"profile\":{\"jstg_abi\":\"" ++
  "jstg-2.2-draft\",\"machine_model\":\"jvm64\",\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\",\"word_bits\":64},\"requires\":[],\"tycon" ++
  "s\":[{\"constructors\":[{\"id\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"False\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"tag\"" ++
  ":1},{\"id\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"True\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"tag\":2}],\"id\":{\"entity" ++
  "\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name\":\"Bool\",\"ns\":\"t\",\"unit\":\"ghc-internal\"}},{\"constructors\":[{\"id\":{\"entity\":\"constructor\"" ++
  ",\"module\":\"GHC.Internal.Types\",\"name\":\"Module\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"tag\":1}],\"id\":{\"entity\":\"tycon\",\"module\":\"GHC.Interna" ++
  "l.Types\",\"name\":\"Module\",\"ns\":\"t\",\"unit\":\"ghc-internal\"}},{\"constructors\":[{\"id\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\"," ++
  "\"name\":\"TrNameS\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"tag\":1},{\"id\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"TrNameD" ++
  "\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"tag\":2}],\"id\":{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name\":\"TrName\",\"ns\":\"t\",\"unit\":" ++
  "\"ghc-internal\"}}],\"version\":\"2.2-draft\"}"

-- | The synthetic entry document bytes ('encodeUtf8' of
-- 'syntheticEntryJstgText').
syntheticEntryJstgBytes :: BS.ByteString
syntheticEntryJstgBytes = case encodeUtf8 syntheticEntryJstgText of
  Right bytes -> bytes
  -- Unreachable for the ASCII literal above; totality only.
  Left _ -> BS.empty

-- | The placeholder source staged beside the synthetic entry
-- document (downstream bytes do not depend on source hashes).
syntheticEntrySourceText :: String
syntheticEntrySourceText =
  "module Main where\nmain :: IO ()\nmain = putStrLn \"Hello JVM!\"\n"

-- | Whether the triple set carries a @Main@ entry triple (its output
-- is @\<stageDir\>/Main.env.json@) whose JSTG document actually
-- defines @:Main@. Anything else (no @Main@ triple, or a @Main@
-- document without @:Main@) needs the synthetic entry triple.
hasMainEntryTriple :: FilePath -> [(FilePath, FilePath, FilePath)] -> IO Bool
hasMainEntryTriple stageDir triples =
  case [doc | (doc, _, out) <- triples, out == stageDir </> "Main" <.> "env.json"] of
    [doc] -> do
      bytesResult <- try (BS.readFile doc) :: IO (Either IOException BS.ByteString)
      case bytesResult of
        Left _ -> return False
        Right bytes -> case decodeNameBytes bytes of
          Left _ -> return False
          Right text -> return ("\"module\":\":Main\"" `isInfixOf` text)
    _ -> return False

-- | Stage the synthetic entry triple in @stageDir@, returning its
-- @--doc@/@--source@/@--out@/@--entry-doc@ arguments: every user
-- triple then takes the helper route ('produceHelperEnvelope' plus
-- 'encodeLibraryEnvelope'). Callers keep reading only the user
-- triples, ignoring the synthetic output.
stageSyntheticEntry :: FilePath -> IO (Either String [String])
stageSyntheticEntry stageDir = do
  let synthDoc = stageDir </> "__ghcjvm_synth_entry.jstg.json"
      synthSrc = stageDir </> "__ghcjvm_synth_entry.hs"
      synthOut = stageDir </> "__ghcjvm_synth_entry.env.json"
  docResult <- try (BS.writeFile synthDoc syntheticEntryJstgBytes) :: IO (Either IOException ())
  case docResult of
    Left err -> return (refuse ("cannot stage synthetic entry document: " ++ show err))
    Right _ -> do
      srcResult <- try (writeFile synthSrc syntheticEntrySourceText) :: IO (Either IOException ())
      case srcResult of
        Left err -> return (refuse ("cannot stage synthetic entry source: " ++ show err))
        Right _ -> return (Right
          ["--doc", synthDoc, "--source", synthSrc, "--out", synthOut
          , "--entry-doc", synthDoc])

-- | Run the pinned module-envelope producer in @stageDir@ with a
-- @PATH@-only child environment over all @(doc, src, out)@
-- triples, plus @--entry-doc@ when more than one module is
-- compiled (the entry module is @Main@). When no triple carries a
-- @Main@ entry document defining @:Main@ (for example compiling
-- @Helper.hs@ alone), a synthetic entry triple is staged and named
-- via @--entry-doc@ so every user triple takes the helper route.
runModuleEnvelope
  :: PureEnvelopeToJarSpec
  -> [(FilePath, String, FilePath)]
  -> [(FilePath, FilePath, FilePath)]
  -> FilePath
  -> IO (Either String ())
runModuleEnvelope spec _ triples stageDir = do
  exeResult <- try (makeAbsolute (petjModuleEnvelopeExe spec)) :: IO (Either IOException FilePath)
  case exeResult of
    Left err -> return (refuse ("cannot resolve module-envelope path: " ++ show err))
    Right absExe -> do
      shaResult <- try (makeAbsolute (petjSha256SumExe spec)) :: IO (Either IOException FilePath)
      case shaResult of
        Left err -> return (refuse ("cannot resolve sha256sum path: " ++ show err))
        Right absSha -> do
          oldPath <- lookupEnv "PATH"
          let combined = case oldPath of
                Just parent | not (null parent) -> petjFrontendToolsDir spec ++ ":" ++ parent
                _ -> petjFrontendToolsDir spec
              tripleArgs = concat
                [["--doc", doc, "--source", src, "--out", out] | (doc, src, out) <- triples]
              entryArgs = case triples of
                _ | length triples > 1 ->
                  case [doc | (doc, _, out) <- triples, out == stageDir </> "Main" <.> "env.json"] of
                    [entryDoc] -> ["--entry-doc", entryDoc]
                    _ -> []
                _ -> []
          hasEntry <- hasMainEntryTriple stageDir triples
          synthResult <- if hasEntry
            then return (Right [] :: Either String [String])
            else stageSyntheticEntry stageDir
          case synthResult of
            Left why -> return (Left why)
            Right synthArgs -> do
              let activeEntryArgs = if null synthArgs then entryArgs else []
                  args = tripleArgs ++ synthArgs ++ activeEntryArgs ++ ["--sha256sum", absSha]
                  cp = (Process.proc absExe args)
                    { Process.env = Just [("PATH", combined)]
                    , Process.cwd = Just stageDir
                    , Process.close_fds = True
                    }
              result <- try (Process.readCreateProcessWithExitCode cp "") ::
                IO (Either IOException (ExitCode, String, String))
              case result of
                Left err -> return (refuse ("module-envelope spawn failed: " ++ show err))
                Right (exitCode, _stdoutText, stderrText) -> case exitCode of
                  ExitSuccess -> return (Right ())
                  _ -> return (refuse ("module-envelope failed: " ++ stderrText))

-- | Read and decode every @.env.json@ with
-- 'decodePackagedEnvelopeBytes'.
readEnvelopeDocs :: [(FilePath, FilePath, FilePath)] -> IO (Either String [PackagedEnvelope])
readEnvelopeDocs triples = do
  results <- forM triples $ \(_, _, out) -> do
    bytesResult <- try (BS.readFile out) :: IO (Either IOException BS.ByteString)
    case bytesResult of
      Left err -> return (Left ("cannot read envelope: " ++ show err) :: Either String PackagedEnvelope)
      Right bytes -> case decodePackagedEnvelopeBytes bytes of
        Left why -> return (Left why :: Either String PackagedEnvelope)
        Right env -> return (Right env)
  return (sequence results)

-- | The standalone assembly inputs for decoded envelopes: the entry
-- is @Main.main@ (the @:Main.main@ identity the launcher
-- enforces).
toEnvelopeAssembleSpec :: PureEnvelopeToJarSpec -> [PackagedEnvelope] -> ExecutableJarSpec
toEnvelopeAssembleSpec spec envs = ExecutableJarSpec
  { ejsBootArchiveJar = petjBootArchiveJar spec
  , ejsEnvelopes = envs
  , ejsEntryModuleName = "Main"
  , ejsEntrySymbol = "main"
  , ejsRtsClassesDir = petjRtsClassesDir spec
  , ejsBcprovJar = petjBcprovJar spec
  , ejsNativeDir = petjNativeDir spec
  , ejsLicensesDir = petjLicensesDir spec
  }

-- | Assemble decoded envelopes using an optional warm
-- 'PreloadedBootCache' when provided.
assembleEnvelopeJar
  :: String
  -> PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> [PackagedEnvelope]
  -> IO (Either String BS.ByteString)
assembleEnvelopeJar prefix spec mCache envs =
  let jarSpec = toEnvelopeAssembleSpec spec envs
  in case (petjPrune spec, mCache, petjBootLinksStoredJar spec) of
    (True, Just cache, Just _) ->
      return (assembleExecutableJarPrunedCachedBytes cache jarSpec)
    (True, Nothing, Just stored) ->
      assembleExecutableJarPrunedBytes stored jarSpec
    (True, _, Nothing) ->
      return (Left (prefix ++ "prune needs the boot links stored archive"))
    (False, Just cache, _) ->
      return (assembleExecutableJarCachedBytes cache jarSpec)
    (False, Nothing, _) ->
      assembleExecutableJarBytes jarSpec

-- | Compile source files via the module-envelope route with an
-- optional warm 'PreloadedBootCache'.
compileSourcesWithBootCachePureBytes
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> [FilePath]
  -> IO (Either String BS.ByteString)
compileSourcesWithBootCachePureBytes spec mCache sources = do
  pre <- verifyEnvelopeInputs spec sources
  case pre of
    Left why -> return (Left why)
    Right _ -> bracket mintStage cleanupStage $ \stageDir -> do
      resolved <- resolveSources stageDir sources
      case resolved of
        Left why -> return (Left why)
        Right triples -> do
          absIncludes <- forM (petjIncludeDirs spec) $ \dir -> do
            absResult <- try (makeAbsolute dir) :: IO (Either IOException FilePath)
            case absResult of
              Left err -> return (Left ("cannot resolve include dir: " ++ show err) :: Either String FilePath)
              Right absDir -> return (Right absDir)
          case sequence absIncludes of
            Left why -> return (Left ("pure envelope-to-jar: " ++ why))
            Right includeDirs -> do
              let absSources = [absSrc | (absSrc, _, _) <- triples]
              frontendResult <- runEnvelopeFrontend spec absSources includeDirs stageDir
              case frontendResult of
                Left why -> return (Left why)
                Right _ -> do
                  let envTriples =
                        [(doc, src, stageDir </> modName <.> "env.json")
                        | (src, modName, doc) <- triples]
                  envelopeResult <- runModuleEnvelope spec triples envTriples stageDir
                  case envelopeResult of
                    Left why -> return (Left why)
                    Right _ -> do
                      docsResult <- readEnvelopeDocs envTriples
                      case docsResult of
                        Left why -> return (Left ("pure envelope-to-jar: " ++ why))
                        Right envs -> assembleEnvelopeJar "pure envelope-to-jar: " spec mCache envs

-- | Compile source files via the module-envelope route to
-- standalone executable JAR bytes in a fresh staging directory
-- that is removed unconditionally.
compileSourcesViaModuleEnvelopePureBytes
  :: PureEnvelopeToJarSpec -> [FilePath] -> IO (Either String BS.ByteString)
compileSourcesViaModuleEnvelopePureBytes spec sources =
  compileSourcesWithBootCachePureBytes spec Nothing sources

-- | Compile source files via the module-envelope route to a
-- standalone executable JAR at @outJar@ in a fresh staging
-- directory that is removed unconditionally.
compileSourcesViaModuleEnvelopePure
  :: PureEnvelopeToJarSpec -> [FilePath] -> FilePath -> IO (Either String ())
compileSourcesViaModuleEnvelopePure spec sources outJar = do
  bytes <- compileSourcesViaModuleEnvelopePureBytes spec sources
  case bytes of
    Left why -> return (Left why)
    Right content -> do
      mkResult <- try (createDirectoryIfMissing True (takeDirectory outJar))
        :: IO (Either IOException ())
      case mkResult of
        Left err -> return (refuse ("cannot create output dir: " ++ show err))
        Right _ -> do
          writeResult <- try (BS.writeFile outJar content) :: IO (Either IOException ())
          case writeResult of
            Left err -> return (refuse ("cannot write " ++ outJar ++ ": " ++ show err))
            Right _ -> return (Right ())

-- ------------------------------------------------------------ JSTG round-trip

-- | Validate every caller-controlled tool input for the envelope
-- route except the sources themselves: the optimization flag, the
-- frontend binary, the tools directory, the module-envelope
-- producer, the sha256sum tool, the boot archive, the prune stored
-- archive, the RTS classes, the bcprov archive, the native/licenses
-- directories and the include directories. Messages carry no
-- prefix; each public entry point adds its own.
validateEnvelopeSpec :: PureEnvelopeToJarSpec -> IO (Either String ())
validateEnvelopeSpec spec =
  if petjOptLevel spec `notElem` ["-O0", "-O1", "-O2"]
    then return (Left ("unsupported optimization flag: " ++ petjOptLevel spec))
    else do
      exeExists <- doesFileExist (petjFrontendExe spec)
      if not exeExists
        then return (Left ("frontend binary is missing: " ++ petjFrontendExe spec))
        else if null (petjFrontendToolsDir spec)
          then return (Left "frontend tools directory is empty")
          else do
            toolsExists <- doesDirectoryExist (petjFrontendToolsDir spec)
            if not toolsExists
              then return (Left ("frontend tools directory is missing: " ++ petjFrontendToolsDir spec))
              else do
                envExists <- doesFileExist (petjModuleEnvelopeExe spec)
                if not envExists
                  then return (Left ("module-envelope binary is missing: " ++ petjModuleEnvelopeExe spec))
                  else do
                    shaExists <- doesFileExist (petjSha256SumExe spec)
                    if not shaExists
                      then return (Left ("sha256sum tool is missing: " ++ petjSha256SumExe spec))
                      else do
                        bootExists <- doesFileExist (petjBootArchiveJar spec)
                        if not bootExists
                          then return (Left ("boot archive is missing: " ++ petjBootArchiveJar spec))
                          else case (petjPrune spec, petjBootLinksStoredJar spec) of
                            (True, Nothing) ->
                              return (Left "prune needs the boot links stored archive")
                            (True, Just stored) -> do
                              storedExists <- doesFileExist stored
                              if not storedExists
                                then return (Left ("boot links stored archive is missing: " ++ stored))
                                else checkDirs
                            _ -> checkDirs
  where
    checkDirs :: IO (Either String ())
    checkDirs = do
      rtsExists <- doesDirectoryExist (petjRtsClassesDir spec)
      if not rtsExists
        then return (Left ("rts dir is missing: " ++ petjRtsClassesDir spec))
        else do
          bcExists <- doesFileExist (petjBcprovJar spec)
          if not bcExists
            then return (Left ("bcprov jar is missing: " ++ petjBcprovJar spec))
            else do
              nativeOk <- checkMaybeDir (petjNativeDir spec) "native dir is missing: "
              case nativeOk of
                Left why -> return (Left why)
                Right _ -> do
                  licOk <- checkMaybeDir (petjLicensesDir spec) "licenses dir is missing: "
                  case licOk of
                    Left why -> return (Left why)
                    Right _ -> checkIncludes (petjIncludeDirs spec)
    checkMaybeDir :: Maybe FilePath -> String -> IO (Either String ())
    checkMaybeDir Nothing _ = return (Right ())
    checkMaybeDir (Just dir) prefix = do
      exists <- doesDirectoryExist dir
      if exists
        then return (Right ())
        else return (Left (prefix ++ dir))
    checkIncludes :: [FilePath] -> IO (Either String ())
    checkIncludes [] = return (Right ())
    checkIncludes (dir : rest) = do
      exists <- doesDirectoryExist dir
      if not exists
        then return (Left ("include dir is missing: " ++ dir))
        else checkIncludes rest

-- | Split a possibly multi-document JSTG stream (newline-delimited
-- JSON objects, as emitted by @--jstg-out -@ for multi-module
-- programs) into individual document texts. A single JSON object
-- yields a singleton list; blank input yields no documents.
splitJsonStream :: String -> Either String [String]
splitJsonStream text = case dropWhile isSpace text of
  [] -> Right []
  s -> do
    (doc, rest) <- takeValue s
    case dropWhile isSpace rest of
      [] -> Right [doc]
      r -> (doc :) <$> splitJsonStream r
  where
    takeValue :: String -> Either String (String, String)
    takeValue s = scan s 0 False False []
      where
        scan :: String -> Int -> Bool -> Bool -> String -> Either String (String, String)
        scan [] _ _ _ _ = Left "truncated JSON document in JSTG stream"
        scan (c : cs) depth inStr esc acc
          | esc = scan cs depth inStr False (c : acc)
          | inStr = case c of
              '\\' -> scan cs depth True True (c : acc)
              '"' -> finish cs depth False False (c : acc)
              _ -> scan cs depth True False (c : acc)
          | c == '"' = scan cs depth True False (c : acc)
          | c == '{' || c == '[' = scan cs (depth + 1) False False (c : acc)
          | c == '}' || c == ']' =
              if depth <= 0
                then Left "unbalanced JSON bracket in JSTG stream"
                else finish cs (depth - 1) False False (c : acc)
          | depth == 0 =
              if isSpace c
                then if null acc
                  then scan cs depth False False acc
                  else Right (reverse acc, c : cs)
                else Left "expected JSON object or array in JSTG stream"
          | otherwise = scan cs depth False False (c : acc)
        finish rest depth' inStr' esc' acc'
          | depth' == 0 = Right (reverse acc', rest)
          | otherwise = scan rest depth' inStr' esc' acc'

-- | Parse one @.jstg@ / @.jstg.json@ input (or stdin @-@ payload)
-- into validated @(moduleName, canonicalBytes)@ documents, splitting
-- multi-document newline-delimited streams. Every document is
-- validated with 'parseJson' plus 'readAstDoc' and must carry
-- non-empty @unit@ and @module@ names. Canonical bytes are the
-- exact document text re-encoded as UTF-8.
parseJstgStreamDocs :: String -> BS.ByteString -> Either String [(String, BS.ByteString)]
parseJstgStreamDocs label bytes = case utf8ToString bytes of
  Left why -> Left ("pure jstg-to-jar: JSTG document is not valid UTF-8 (" ++ label ++ "): " ++ why)
  Right text -> case splitJsonStream text of
    Left why -> Left ("pure jstg-to-jar: cannot split JSTG stream (" ++ label ++ "): " ++ why)
    Right [] -> Left ("pure jstg-to-jar: empty JSTG document (" ++ label ++ ")")
    Right chunks -> forM chunks $ \chunk ->
      case parseJson chunk of
        Left why -> Left ("pure jstg-to-jar: JSTG parse refused (" ++ label ++ "): " ++ why)
        Right jval -> case readAstDocWithEnvelope bootArchiveAstEnvelope jval of
          Left why -> Left ("pure jstg-to-jar: JSTG document refused (" ++ label ++ "): " ++ why)
          Right doc
            | null (astUnit doc) -> Left ("pure jstg-to-jar: JSTG document has empty unit (" ++ label ++ ")")
            | null (astModule doc) -> Left ("pure jstg-to-jar: JSTG document has empty module (" ++ label ++ ")")
            | not (isValidUnitName (astUnit doc)) ->
                Left ("pure jstg-to-jar: invalid unit name in " ++ label ++ ": " ++ show (astUnit doc))
            | not (isValidHaskellModuleName (astModule doc)) ->
                Left ("pure jstg-to-jar: invalid module name in " ++ label ++ ": " ++ show (astModule doc))
            | otherwise -> case encodeUtf8 chunk of
                Left why -> Left ("pure jstg-to-jar: JSTG document re-encode refused (" ++ label ++ "): " ++ why)
                Right canonical -> Right (astModule doc, canonical)

-- | Emit canonical JSTG documents for @.hs@/@.lhs@ sources:
-- validate the spec and the non-empty source list, run
-- @ghc-jvm-frontend --jstg-out@ in an owned temporary staging
-- directory, validate every emitted @\<Module\>.jstg.json@ with
-- 'parseJson' plus 'readAstDoc', and return the raw bytes in sorted
-- @fileName@ order.
emitJstgForSourcesPure :: PureEnvelopeToJarSpec -> [FilePath] -> IO (Either String [(FilePath, BS.ByteString)])
emitJstgForSourcesPure spec sources =
  emitJstgForSourcesWithPure spec [(src, ".lhs" `isSuffixOf` src) | src <- sources]

-- | Validate a literate-aware source list: only plain (non-@-x
-- lhs@) sources face the @.hs@\/@.lhs@ suffix check; every source
-- must exist. Messages carry no prefix; each public entry point
-- adds its own.
validateLhsAwareSources :: [(FilePath, Bool)] -> IO (Either String ())
validateLhsAwareSources pairs = case pairs of
  [] -> return (Left "no source files given")
  _ -> case [src | (src, False) <- pairs, not (isHsInput src)] of
    (bad : _) -> return (Left ("source file is not a Haskell source: " ++ bad))
    [] -> do
      missing <- forM pairs $ \(src, _) -> do
        exists <- doesFileExist src
        return (if exists then Nothing else Just src)
      case [src | Just src <- missing] of
        (bad : _) -> return (Left ("source file is missing: " ++ bad))
        [] -> return (Right ())

-- | 'emitJstgForSourcesPure' with an explicit literate flag per
-- source, for @-x lhs@ inputs whose file name does not end in
-- @.lhs@.
emitJstgForSourcesWithPure :: PureEnvelopeToJarSpec -> [(FilePath, Bool)] -> IO (Either String [(FilePath, BS.ByteString)])
emitJstgForSourcesWithPure spec sources = do
  pre <- validateEnvelopeSpec spec
  case pre of
    Left why -> return (Left ("pure jstg-emit: " ++ stripSourcePrefix why))
    Right _ -> do
      -- Literate @-x lhs@ inputs need no @.hs@\/@.lhs@ suffix: only
      -- plain sources face the suffix check; every source must
      -- exist.
      pathCheck <- validateLhsAwareSources sources
      case pathCheck of
        Left why -> return (Left ("pure jstg-emit: " ++ stripSourcePrefix why))
        Right _ -> bracket mintStage cleanupStage $ \stageDir -> do
          resolved <- resolveSourcesAllowNoMainWith stageDir sources
          case resolved of
            Left why -> return (Left ("pure jstg-emit: " ++ stripSourcePrefix why))
            Right triples -> do
              absIncludes <- forM (petjIncludeDirs spec) $ \dir -> do
                absResult <- try (makeAbsolute dir) :: IO (Either IOException FilePath)
                case absResult of
                  Left err -> return (Left ("cannot resolve include dir: " ++ show err) :: Either String FilePath)
                  Right absDir -> return (Right absDir)
              case sequence absIncludes of
                Left why -> return (Left ("pure jstg-emit: " ++ stripSourcePrefix why))
                Right includeDirs -> do
                  let absSources = [absSrc | (absSrc, _, _) <- triples]
                  frontendResult <- runEnvelopeFrontend spec absSources includeDirs stageDir
                  case frontendResult of
                    Left why -> return (Left ("pure jstg-emit: " ++ stripSourcePrefix why))
                    Right _ -> readBack triples
  where
    readBack :: [(FilePath, String, FilePath)] -> IO (Either String [(FilePath, BS.ByteString)])
    readBack triples = do
      results <- forM triples $ \(_, _, docPath) -> do
        bytesResult <- try (BS.readFile docPath) :: IO (Either IOException BS.ByteString)
        case bytesResult of
          Left err -> return (Left ("cannot read emitted JSTG document " ++ docPath ++ ": " ++ show err) :: Either String (FilePath, BS.ByteString))
          Right bytes -> case utf8ToString bytes of
            Left why -> return (Left ("emitted JSTG document is not valid UTF-8 (" ++ docPath ++ "): " ++ why) :: Either String (FilePath, BS.ByteString))
            Right text -> case parseJson text of
              Left why -> return (Left ("emitted JSTG parse refused (" ++ docPath ++ "): " ++ why) :: Either String (FilePath, BS.ByteString))
              Right jval -> case readAstDocWithEnvelope bootArchiveAstEnvelope jval of
                Left why -> return (Left ("emitted JSTG document refused (" ++ docPath ++ "): " ++ why) :: Either String (FilePath, BS.ByteString))
                Right doc
                  | not (isValidUnitName (astUnit doc)) ->
                      return (Left ("emitted JSTG document has invalid unit name (" ++ docPath ++ "): " ++ show (astUnit doc)) :: Either String (FilePath, BS.ByteString))
                  | not (isValidHaskellModuleName (astModule doc)) ->
                      return (Left ("emitted JSTG document has invalid module name (" ++ docPath ++ "): " ++ show (astModule doc)) :: Either String (FilePath, BS.ByteString))
                  | otherwise -> return (Right (takeFileName docPath, bytes))
      case sequence results of
        Left why -> return (Left ("pure jstg-emit: " ++ stripSourcePrefix why))
        Right pairs -> return (Right (sort pairs))

-- | Split and validate labeled JSTG inputs (from @.jstg@ /
-- @.jstg.json@ files or parsed stdin @-@) into flat
-- @(moduleName, canonicalBytes)@ documents, refusing duplicate
-- module names. @prefix@ heads the duplicate-module refusal so each
-- entry point keeps its own error family.
parseJstgDocsPure
  :: String -> [(String, BS.ByteString)] -> Either String [(String, BS.ByteString)]
parseJstgDocsPure prefix labeledDocs =
  case sequence [parseJstgStreamDocs label bytes | (label, bytes) <- labeledDocs] of
    Left why -> Left why
    Right nested ->
      let docs = concat nested
          mods = [modName | (modName, _) <- docs]
      -- See Note [HsCodegenCompileSpeed linear module checks].
      in case hasNoDupModules mods of
        False -> Left (prefix ++ "duplicate module across JSTG documents")
        True -> Right docs

-- | Stage validated JSTG documents with deterministic
-- @\<Module\>.jstg.json@ names plus deterministic placeholder
-- sources (downstream bytes do not depend on source hashes), run the
-- module-envelope producer, and decode the finished envelopes.
stageJstgDocsToEnvelopesPure
  :: PureEnvelopeToJarSpec -> [(String, BS.ByteString)] -> IO (Either String [PackagedEnvelope])
stageJstgDocsToEnvelopesPure spec docs = bracket mintStage cleanupStage $ \stageDir -> do
  let jstgDir = stageDir </> "jstg"
  mkResult <- try (createDirectory jstgDir) :: IO (Either IOException ())
  case mkResult of
    Left err -> return (Left ("pure jstg-to-jar: cannot create JSTG staging dir: " ++ show err))
    Right _ -> do
      writeResults <- forM docs $ \(modName, bytes) -> do
        let docPath = jstgDir </> modName <.> "jstg.json"
            srcPath = stageDir </> modName <.> "hs"
            outPath = stageDir </> modName <.> "env.json"
        docResult <- try (BS.writeFile docPath bytes) :: IO (Either IOException ())
        case docResult of
          Left err -> return (Left ("cannot stage JSTG document " ++ modName ++ ": " ++ show err) :: Either String (FilePath, FilePath, FilePath))
          Right _ -> do
            srcResult <- try (BS.writeFile srcPath (placeholderSource modName)) :: IO (Either IOException ())
            case srcResult of
              Left err -> return (Left ("cannot stage placeholder source " ++ modName ++ ": " ++ show err) :: Either String (FilePath, FilePath, FilePath))
              Right _ -> return (Right (docPath, srcPath, outPath))
      case sequence writeResults of
        Left why -> return (Left ("pure jstg-to-jar: " ++ stripSourcePrefix why))
        Right triples -> do
          envelopeResult <- runModuleEnvelope spec [] triples stageDir
          case envelopeResult of
            Left why -> return (Left ("pure jstg-to-jar: " ++ stripSourcePrefix why))
            Right _ -> do
              docsResult <- readEnvelopeDocs triples
              case docsResult of
                Left why -> return (Left ("pure jstg-to-jar: " ++ stripSourcePrefix why))
                Right envs -> return (Right envs)
  where
    placeholderSource :: String -> BS.ByteString
    placeholderSource modName = case encodeUtf8 ("-- JSTG round-trip placeholder source for module " ++ modName ++ "\n") of
      Right bytes -> bytes
      Left _ -> BS.empty

-- | Validate labeled JSTG inputs and lower them to finished
-- envelopes without assembling a JAR: the @-c@ (stop after
-- @.class@) route. Unlike the executable route, a missing entry
-- module @Main@ is not refused here; linking decides.
compileJstgDocsToEnvelopesPure
  :: PureEnvelopeToJarSpec -> [(String, BS.ByteString)] -> IO (Either String [PackagedEnvelope])
compileJstgDocsToEnvelopesPure spec labeledDocs = do
  pre <- validateEnvelopeSpec spec
  case pre of
    Left why -> return (Left ("pure jstg-to-jar: " ++ stripSourcePrefix why))
    Right _ -> case labeledDocs of
      [] -> return (Left "pure jstg-to-jar: no JSTG documents given")
      _ -> case parseJstgDocsPure "pure jstg-to-jar: " labeledDocs of
        Left why -> return (Left why)
        Right docs -> stageJstgDocsToEnvelopesPure spec docs

-- | Compile validated JSTG documents (from @.jstg@ / @.jstg.json@
-- files or parsed stdin @-@) to a standalone executable JAR using an
-- optional warm 'PreloadedBootCache'.
compileJstgDocsWithBootCachePureBytes
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> [(String, BS.ByteString)]
  -> IO (Either String BS.ByteString)
compileJstgDocsWithBootCachePureBytes spec mCache labeledDocs = do
  pre <- validateEnvelopeSpec spec
  case pre of
    Left why -> return (Left ("pure jstg-to-jar: " ++ stripSourcePrefix why))
    Right _ -> case labeledDocs of
      [] -> return (Left "pure jstg-to-jar: no JSTG documents given")
      _ -> case parseJstgDocsPure "pure jstg-to-jar: " labeledDocs of
        Left why -> return (Left why)
        -- See Note [B3 Codegen Atoms Perf]: short-circuit, no name list.
        Right docs -> case any (\(modName, _) -> modName == "Main") docs of
          False -> return (Left "pure jstg-to-jar: entry module Main is missing among the JSTG documents")
          True -> do
            envsResult <- stageJstgDocsToEnvelopesPure spec docs
            case envsResult of
              Left why -> return (Left why)
              Right envs -> assembleEnvelopeJar "pure jstg-to-jar: " spec mCache envs

-- | Compile validated JSTG documents (from @.jstg@ / @.jstg.json@
-- files or parsed stdin @-@) to a standalone executable JAR: split
-- multi-document streams, validate every document, refuse duplicate
-- module names and a missing entry module @Main@, stage the document
-- bytes with deterministic @\<Module\>.jstg.json@ names plus
-- deterministic placeholder sources (the final JAR bytes do not
-- depend on source hashes), then run the exact Step 2-4 pipeline
-- (module-envelope, envelope decode, executable assembly, pruned
-- when requested).
compileJstgDocsViaModuleEnvelopePureBytes :: PureEnvelopeToJarSpec -> [(String, BS.ByteString)] -> IO (Either String BS.ByteString)
compileJstgDocsViaModuleEnvelopePureBytes spec labeledDocs =
  compileJstgDocsWithBootCachePureBytes spec Nothing labeledDocs

-- ------------------------------------------------------------ MSTG 3.0 Phase 0 driver pipeline

-- | The MSTG side of one driver invocation: which optimization passes
-- run, whether 'MstgLint' verification is fail-closed, and which
-- MSTG artifacts (@--mstg-out@, @--bmstg-out@, dumps) are emitted.
-- JSTG inputs are lifted through 'MstgBridge.fromJstgDoc' (inside
-- 'decodeDriverInput'); @.mstg@\/@.bmstg@ inputs thaw directly. Every
-- driven module lowers back through 'MstgBridge.toJstgDoc' plus
-- 'JstgWriter' into the existing envelope route, so the legacy
-- @ClassFileWriter@ path needs no change.
data MstgDriverRequest = MstgDriverRequest
  { mdrOptPasses :: !(Maybe (Maybe [String]))
  -- ^ Nothing: @--opt-mstg@ absent (identity lowering, zero passes).
  -- Just Nothing: bare @--opt-mstg@ (default 6-pass pipeline).
  -- Just (Just passes): explicit @--opt-mstg=\<passes\>@ list.
  , mdrLint :: !Bool
  -- ^ @-dmstg-lint@ (fail closed) versus @-fno-mstg-lint@.
  , mdrDumpRaw :: !Bool
  -- ^ @-ddump-mstg-raw@ (alias @-ddump-mstg-core@): pre-opt dump.
  , mdrDump :: !Bool
  -- ^ @-ddump-mstg@: post-opt dump.
  , mdrMstgOut :: !(Maybe FilePath)
  -- ^ @--mstg-out DIR@: post-opt canonical @.mstg@ per module.
  , mdrBmstgOut :: !(Maybe FilePath)
  -- ^ @--bmstg-out DIR@: post-opt @.bmstg@ per module.
  } deriving (Show, Eq)

-- | The driver default: identity lowering with fail-closed lint and
-- no extra artifacts. The pipeline only engages when the caller asks
-- (see 'mstgRequestEngaged').
defaultMstgDriverRequest :: MstgDriverRequest
defaultMstgDriverRequest = MstgDriverRequest Nothing True False False Nothing Nothing

-- | Whether the MSTG pipeline engages for this invocation: an
-- @.mstg@\/@.bmstg@ input is present, or an output/opt/dump flag was
-- passed. An explicit @-dmstg-lint@\/@-fno-mstg-lint@ alone does not
-- engage the pipeline; it only configures the engaged one.
mstgRequestEngaged :: MstgDriverRequest -> Bool -> Bool
mstgRequestEngaged req hasMstgInputs =
  hasMstgInputs || hasOut || hasOpt || mdrDumpRaw req || mdrDump req
  where
    hasOut = case (mdrMstgOut req, mdrBmstgOut req) of
      (Nothing, Nothing) -> False
      _ -> True
    hasOpt = case mdrOptPasses req of
      Nothing -> False
      Just _ -> True

-- | One driven module: the lowered post-optimization JSTG bytes for
-- the envelope route, plus the MSTG artifacts the output flags
-- request.
data MstgDrivenInput = MstgDrivenInput
  { mdiModule :: !String
  , mdiJstgBytes :: !BS.ByteString
  , mdiMstgText :: !BS.ByteString
  , mdiMstgBinary :: !BS.ByteString
  , mdiMstgRawText :: !BS.ByteString
  } deriving (Show, Eq)

-- | The pure result of driving labeled inputs: lowered JSTG docs plus
-- the file payloads the caller writes (@--mstg-out@,
-- @--bmstg-out@, dumps). File names are module-based
-- (@\<Module\>.mstg@, @\<Module\>.bmstg@, @\<Module\>.dump-mstg-raw@,
-- @\<Module\>.dump-mstg@); the caller chooses the directories.
data MstgDriveResult = MstgDriveResult
  { mdvInputs :: ![MstgDrivenInput]
  , mdvMstgTextFiles :: ![(FilePath, BS.ByteString)]
  , mdvMstgBinaryFiles :: ![(FilePath, BS.ByteString)]
  , mdvDumpFiles :: ![(FilePath, BS.ByteString)]
  } deriving (Show, Eq)

-- | Resolve the optimizer pass list for a driver request. An absent
-- flag means identity lowering (zero passes); a bare flag means the
-- shared default 6-pass pipeline; an explicit list resolves through
-- 'MstgDriverPipeline.resolvePasses' (@none@ selects zero passes).
resolveDriverPasses :: Maybe (Maybe [String]) -> Either String [MstgToDo]
resolveDriverPasses Nothing = Right []
resolveDriverPasses (Just Nothing) = Right defaultPipeline
resolveDriverPasses (Just (Just names)) = resolvePasses (Just names)

renderLintErrors :: [LintError] -> String
renderLintErrors errs = intercalate "; " [lintScope err ++ ": " ++ lintMessage err | err <- errs]

-- | Drive labeled inputs through the MSTG pipeline: decode (thaw or
-- JSTG lift), fail-closed 'lintModule' when requested, run the
-- selected passes with per-boundary lint, and lower back to canonical
-- JSTG bytes through 'toJstgDoc' plus 'JstgWriter'. The writer output
-- is re-parsed through the real JSTG reader (fail closed) and the
-- module identity is checked, so a writer skew can never silently
-- reach the envelope. Duplicate modules across inputs are refused.
driveMstgLabeled :: MstgDriverRequest -> [(FilePath, BS.ByteString, InputFormat)] -> Either String MstgDriveResult
driveMstgLabeled req labeled = do
  driven <- mapM driveOne labeled
  let mods = [mdiModule input | input <- driven]
  -- See Note [HsCodegenCompileSpeed linear module checks].
  case hasNoDupModules mods of
    False -> Left "pure mstg-drive: duplicate module across MSTG documents"
    True ->
      Right
        ( MstgDriveResult
            driven
            [ (mdiModule input <.> "mstg", mdiMstgText input)
            | input <- driven
            , hasMstgOut
            ]
            [ (mdiModule input <.> "bmstg", mdiMstgBinary input)
            | input <- driven
            , hasBmstgOut
            ]
            ( [ (mdiModule input <.> "dump-mstg-raw", mdiMstgRawText input)
              | input <- driven
              , mdrDumpRaw req
              ]
                ++ [ (mdiModule input <.> "dump-mstg", mdiMstgText input)
                   | input <- driven
                   , mdrDump req
                   ]
            )
        )
  where
    hasMstgOut = case mdrMstgOut req of
      Nothing -> False
      Just _ -> True
    hasBmstgOut = case mdrBmstgOut req of
      Nothing -> False
      Just _ -> True
    env = (defaultOptEnv jvm25Profile) {envLint = mdrLint req}
    driveOne (label, bytes, format) = do
      pre <- withLabel label (decodeDriverInput jvm25Profile format bytes)
      _ <- case mdrLint req of
        True -> withLintLabel label (lintModule pre)
        False -> Right ()
      passes <- withLabel label (resolveDriverPasses (mdrOptPasses req))
      post <- withLintLabel label (runMstgPipeline env passes pre)
      doc <- withLabel label (toJstgDoc post)
      _ <- withLabel label (checkModuleNames doc)
      let jstgBytes = writeAstDocBytes doc
          mstgTextBytes = if hasMstgOut || mdrDump req then freezeText post else BS.empty
          mstgBinBytes = if hasBmstgOut then freezeBinary post else BS.empty
          mstgRawBytes = if mdrDumpRaw req then freezeText pre else BS.empty
      Right
        ( MstgDrivenInput
            (mstgName post)
            jstgBytes
            mstgTextBytes
            mstgBinBytes
            mstgRawBytes
        )
    withLabel :: FilePath -> Either String a -> Either String a
    withLabel label = either (Left . (("pure mstg-drive (" ++ label ++ "): ") ++)) Right
    withLintLabel :: FilePath -> Either [LintError] a -> Either String a
    withLintLabel label = either (Left . (("pure mstg-drive (" ++ label ++ "): ") ++) . renderLintErrors) Right
    checkModuleNames doc = case (isValidUnitName (astUnit doc), isValidHaskellModuleName (astModule doc)) of
      (True, True) -> Right ()
      _ -> Left ("invalid module identity: " ++ show (astUnit doc) ++ "/" ++ show (astModule doc))

-- | Check whether a C source file includes private GHC RTS headers
-- (@Rts.h@, @Stg.h@, @RtsAPI.h@), which are refused per @INV-FFI-003@.
hasPrivateRtsHeader :: String -> Bool
hasPrivateRtsHeader text = any isPrivateInclude (lines text)
  where
    isPrivateInclude :: String -> Bool
    isPrivateInclude line =
      case dropWhile isSpace line of
        ('#' : afterHash) ->
          let afterInc = dropWhile isSpace afterHash
          in case splitAt 7 afterInc of
            ("include", rest) ->
              let hdr = takeWhile (\c -> not (isSpace c)) (dropWhile isSpace rest)
              in hdr `elem`
                [ "<Rts.h>", "\"Rts.h\""
                , "<Stg.h>", "\"Stg.h\""
                , "<RtsAPI.h>", "\"RtsAPI.h\""
                ]
            _ -> False
        _ -> False

-- | Compile companion @.c@ sources into a native shared library
-- (@META-INF/native/libuser_cbits.dylib@ on macOS or @.so@ on Linux),
-- refusing private GHC RTS headers (@INV-FFI-003@).
compileCompanionCSourcesPure
  :: PureEnvelopeToJarSpec
  -> [String]
  -> [FilePath]
  -> IO (Either String (FilePath, BS.ByteString))
compileCompanionCSourcesPure spec extraCFlags cFiles = do
  checks <- forM cFiles $ \cFile -> do
    exists <- doesFileExist cFile
    if not exists
      then return (Left ("pure envelope-to-jar: C source file is missing: " ++ cFile))
      else do
        absRes <- try (makeAbsolute cFile) :: IO (Either IOException FilePath)
        case absRes of
          Left err -> return (Left ("pure envelope-to-jar: cannot resolve C source " ++ cFile ++ ": " ++ show err))
          Right absC -> do
            bsRes <- try (BS.readFile absC) :: IO (Either IOException BS.ByteString)
            case bsRes of
              Left err -> return (Left ("pure envelope-to-jar: cannot read C source " ++ cFile ++ ": " ++ show err))
              Right bs -> do
                let txt = case decodeNameBytes bs of
                      Right s -> s
                      Left _ -> ""
                if hasPrivateRtsHeader txt
                  then return (Left ("pure envelope-to-jar: refused private GHC RTS header in " ++ cFile ++ " (INV-FFI-003)"))
                  else return (Right absC)
  case sequence checks of
    Left why -> return (Left why)
    Right absCFiles -> bracket mintStage cleanupStage $ \stageDir -> do
      let repoRoot = takeDirectory (takeDirectory (takeDirectory (petjBootArchiveJar spec)))
          repoInc = repoRoot </> "include"
          libName = if os == "darwin" then "libuser_cbits.dylib" else "libuser_cbits.so"
          outLib = stageDir </> libName
          sharedFlags = if os == "darwin" then ["-dynamiclib"] else ["-shared", "-fPIC"]
          candClang = petjFrontendToolsDir spec </> "clang"
      hasCandClang <- doesFileExist candClang
      ccExe <- if hasCandClang
        then return candClang
        else do
          mCc <- findExecutable "cc"
          return (maybe "/usr/bin/cc" id mCc)
      oldPath <- lookupEnv "PATH"
      let combinedPath = case oldPath of
            Just parent | not (null parent) -> petjFrontendToolsDir spec ++ ":" ++ parent
            _ -> petjFrontendToolsDir spec
          incFlags = ["-I" ++ repoInc] ++ ["-I" ++ d | d <- petjIncludeDirs spec]
          args = sharedFlags ++ ["-O1", "-Wno-everything"] ++ incFlags ++ extraCFlags ++ absCFiles ++ ["-o", outLib]
          cp = (Process.proc ccExe args)
            { Process.env = Just [("PATH", combinedPath)]
            , Process.cwd = Just stageDir
            , Process.close_fds = True
            }
      res <- try (Process.readCreateProcessWithExitCode cp "") ::
        IO (Either IOException (ExitCode, String, String))
      case res of
        Left err -> return (Left ("pure envelope-to-jar: C compiler spawn failed: " ++ show err))
        Right (ExitSuccess, _, _) -> do
          libRes <- try (BS.readFile outLib) :: IO (Either IOException BS.ByteString)
          case libRes of
            Left err -> return (Left ("pure envelope-to-jar: cannot read compiled C library: " ++ show err))
            Right libBytes -> return (Right ("META-INF/native/" ++ libName, libBytes))
        Right (_, _, errText) ->
          return (Left ("pure envelope-to-jar: C compilation failed: " ++ errText))

-- | Compile mixed inputs to a standalone executable JAR using an
-- optional warm 'PreloadedBootCache'.
compileInputsWithBootCachePureBytes
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> [FilePath]
  -> Maybe BS.ByteString
  -> IO (Either String BS.ByteString)
compileInputsWithBootCachePureBytes spec mCache inputs mStdin = case inputs of
  [] -> return (Left "pure envelope-to-jar: no source files given")
  _ -> case [p | p <- inputs, p /= "-", not (isJstgInput p), not (isHsInput p), not (".c" `isSuffixOf` p)] of
    (bad : _) -> return (Left ("pure envelope-to-jar: unsupported input file extension: " ++ bad))
    [] -> do
      let hsFiles = [p | p <- inputs, p /= "-", isHsInput p]
          cFiles = [p | p <- inputs, p /= "-", ".c" `isSuffixOf` p]
          jstgFiles = [p | p <- inputs, isJstgInput p]
      cLibRes <- if null cFiles
        then return (Right Nothing)
        else fmap Just <$> compileCompanionCSourcesPure spec [] cFiles
      case cLibRes of
        Left why -> return (Left why)
        Right mCEntry -> do
          stdinDocs <- case ("-" `elem` inputs, mStdin) of
            (False, _) -> return (Right [] :: Either String [(String, BS.ByteString)])
            (True, Just bs) -> return (Right [("stdin", bs)])
            (True, Nothing) -> return (Left "pure envelope-to-jar: no stdin bytes provided for stdin")
          case stdinDocs of
            Left why -> return (Left why)
            Right stdinPairs -> do
              fileResults <- forM jstgFiles $ \p -> do
                bytesResult <- try (BS.readFile p) :: IO (Either IOException BS.ByteString)
                case bytesResult of
                  Left err -> return (Left ("pure envelope-to-jar: cannot read JSTG input " ++ p ++ ": " ++ show err) :: Either String (String, BS.ByteString))
                  Right bs -> return (Right (p, bs))
              case sequence fileResults of
                Left why -> return (Left why)
                Right filePairs -> do
                  let jstgInputs = stdinPairs ++ filePairs
                  baseRes <- case (hsFiles, jstgInputs) of
                    (_, []) -> compileSourcesWithBootCachePureBytes spec mCache hsFiles
                    ([], jstg) -> compileJstgDocsWithBootCachePureBytes spec mCache jstg
                    (hs, jstg) -> do
                      emitted <- emitJstgForSourcesPure spec hs
                      case emitted of
                        Left why -> return (Left why)
                        Right pairs ->
                          compileJstgDocsWithBootCachePureBytes spec mCache (jstg ++ pairs)
                  case (baseRes, mCEntry) of
                    (Right jarBytes, Nothing) -> return (Right jarBytes)
                    (Right jarBytes, Just cEntry) -> return (spliceExtraJarEntries [cEntry] jarBytes)
                    -- No JVM-compiler fallback: a pure-compile failure is
                    -- returned as the Haskell error, never re-driven
                    -- through ghcjvm.compiler.Main.
                    (Left why, _) -> return (Left why)

-- | Compile mixed inputs to a standalone executable JAR: @.hs@
-- files go through the frontend, @.jstg@ / @.jstg.json@ files and
-- @-@ (stdin bytes passed as @Maybe BS.ByteString@) contribute
-- JSTG documents directly, and anything else is refused. With only
-- @.hs@ files this delegates to
-- 'compileSourcesViaModuleEnvelopePureBytes' and produces
-- byte-identical @.jar@ output.
compileInputsViaModuleEnvelopePureBytes :: PureEnvelopeToJarSpec -> [FilePath] -> Maybe BS.ByteString -> IO (Either String BS.ByteString)
compileInputsViaModuleEnvelopePureBytes spec inputs mStdin =
  compileInputsWithBootCachePureBytes spec Nothing inputs mStdin

-- ------------------------------------------------------------ Class phase products and library links

-- | Lower finished envelopes to their Class-phase product rows
-- (@\<owner\>.class@, @\<owner\>.link.json@, plus
-- @META-INF/ghcjvm/entry.json@ for the entry envelope): the bytes
-- @-c@ writes. When @dropEntry@ holds (library emission), the entry
-- record row is stripped.
envelopesToClassRows :: Bool -> [PackagedEnvelope] -> Either String [(FilePath, BS.ByteString)]
envelopesToClassRows dropEntry envs = do
  rows <- concat <$> mapM packageEnvelope envs
  case dropEntry of
    True -> Right [(path, bytes) | (path, bytes) <- rows, path /= "META-INF/ghcjvm/entry.json"]
    False -> Right rows

-- | Whether a Class-phase directory entry is admitted: per-module
-- @.class@ / @.link.json@ rows plus the whole-program entry record.
-- Anything else (stray files, manifests, signatures) is refused
-- rather than silently dropped.
isAdmittedClassRow :: FilePath -> Bool
isAdmittedClassRow rel =
  ".class" `isSuffixOf` rel
    || ".link.json" `isSuffixOf` rel
    || rel == "META-INF/ghcjvm/entry.json"

-- | The class row a @.link.json@ manifest names: the @class@
-- field carries the owner's archive stem (for example
-- @hs/main/Main@), so an explicitly passed row lands exactly where
-- the @-c@ directory form carries it.
linkClassOf :: FilePath -> BS.ByteString -> Either String FilePath
linkClassOf path bytes = case decodeNameBytes bytes of
  Left why -> Left ("pure class-to-jar: link manifest is not valid UTF-8 (" ++ path ++ "): " ++ why)
  Right text -> case parseJson text of
    Left why -> Left ("pure class-to-jar: cannot read class row of " ++ path ++ ": " ++ why)
    Right (JObj fields) -> case lookup "class" fields of
      Just (JStr cls) | isValidClassRow cls -> Right cls
      _ -> Left ("pure class-to-jar: link manifest has no class row: " ++ path)
    Right _ -> Left ("pure class-to-jar: link manifest is not an object: " ++ path)
  where
    isValidClassRow :: String -> Bool
    isValidClassRow ('/' : _) = False
    isValidClassRow s =
      not (null s)
        && '\0' `notElem` s
        && not (".." `isInfixOf` s)

-- | Collect Class-phase product rows from @.class@ / @.link.json@
-- inputs: an explicit @entry.json@ maps to
-- @META-INF/ghcjvm/entry.json@, while every other explicit file is
-- placed through its manifest's @class@ row (a @.class@ file reads
-- its @.link.json@ sibling when present, otherwise its internal
-- binary class name), so explicit files land exactly where the @-c@
-- directory form carries them. A directory contributes its admitted
-- rows recursively: compiler-emitted rows keep their relative paths,
-- while sibling-less prebuilt @.class@ files land at their binary
-- class paths. At least one @.class@ row is required.
collectClassRowsPure :: [FilePath] -> IO (Either String [(FilePath, BS.ByteString)])
collectClassRowsPure inputs = do
  results <- forM inputs collectOne
  case sequence results of
    Left why -> return (Left why)
    Right nested ->
      let rows = concat nested
      in case rows of
        [] -> return (Left "pure class-to-jar: no .class inputs given")
        _ -> case [path | (path, _) <- rows, ".class" `isSuffixOf` path] of
          [] -> return (Left "pure class-to-jar: no .class files among the inputs")
          _ -> return (Right rows)
  where
    collectOne :: FilePath -> IO (Either String [(FilePath, BS.ByteString)])
    collectOne path = do
      isDir <- doesDirectoryExist path
      if isDir
        then collectDir path ""
        else do
          isFile <- doesFileExist path
          if not isFile
            then return (Left ("pure class-to-jar: input is missing: " ++ path))
            else case takeFileName path of
              "entry.json" -> readRow "META-INF/ghcjvm/entry.json" path
              name
                | ".link.json" `isSuffixOf` name -> do
                    bytesResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
                    case bytesResult of
                      Left err -> return (Left ("pure class-to-jar: cannot read " ++ path ++ ": " ++ show err))
                      Right bytes -> case linkClassOf path bytes of
                        Left why -> return (Left why)
                        Right cls -> return (Right [(cls ++ ".link.json", bytes)])
                | ".class" `isSuffixOf` name -> do
                    let sib = replaceExtension path ".link.json"
                    sibExists <- doesFileExist sib
                    if not sibExists
                      then do
                        bytesResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
                        case bytesResult of
                          Left err -> return (Left ("pure class-to-jar: cannot read " ++ path ++ ": " ++ show err))
                          Right bytes -> case classFileBinaryName bytes of
                            Left why -> return (Left (why ++ " (" ++ path ++ ")"))
                            Right binary -> return (Right [(binary ++ ".class", bytes)])
                      else do
                        sibResult <- try (BS.readFile sib) :: IO (Either IOException BS.ByteString)
                        case sibResult of
                          Left err -> return (Left ("pure class-to-jar: cannot read " ++ sib ++ ": " ++ show err))
                          Right sibBytes -> case linkClassOf sib sibBytes of
                            Left why -> return (Left why)
                            Right cls -> readRow (cls ++ ".class") path
                | otherwise -> return (Left ("pure class-to-jar: not a Class-phase product (want .class, .link.json or entry.json): " ++ path))
    readRow :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
    readRow rowPath path = do
      bytesResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case bytesResult of
        Left err -> return (Left ("pure class-to-jar: cannot read " ++ path ++ ": " ++ show err))
        Right bytes -> return (Right [(rowPath, bytes)])
    collectDir :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
    collectDir root rel = do
      let dir = if null rel then root else root </> rel
      namesResult <- try (listDirectory dir) :: IO (Either IOException [FilePath])
      case namesResult of
        Left err -> return (Left ("pure class-to-jar: cannot list " ++ dir ++ ": " ++ show err))
        Right names -> do
          results <- forM (sort names) $ \name -> do
            let relPath = if null rel then name else rel ++ "/" ++ name
                full = root </> relPath
            isSubDir <- doesDirectoryExist full
            isRegFile <- doesFileExist full
            case (isSubDir, isRegFile) of
              (True, _) -> collectDir root relPath
              (False, True)
                | isAdmittedClassRow relPath -> do
                    bytesResult <- try (BS.readFile full) :: IO (Either IOException BS.ByteString)
                    case bytesResult of
                      Left err -> return (Left ("pure class-to-jar: cannot read " ++ full ++ ": " ++ show err) :: Either String [(FilePath, BS.ByteString)])
                      Right bytes
                        | ".class" `isSuffixOf` relPath -> do
                            let sibFull = replaceExtension full ".link.json"
                            sibExists <- doesFileExist sibFull
                            case sibExists of
                              True -> return (Right [(relPath, bytes)])
                              False -> case classFileBinaryName bytes of
                                Left why -> return (Left (why ++ " (" ++ full ++ ")") :: Either String [(FilePath, BS.ByteString)])
                                Right binary -> return (Right [(binary ++ ".class", bytes)])
                        | otherwise -> return (Right [(relPath, bytes)])
                | otherwise -> return (Left ("pure class-to-jar: not a Class-phase product: " ++ full) :: Either String [(FilePath, BS.ByteString)])
              _ -> return (Left ("pure class-to-jar: not a regular file: " ++ full) :: Either String [(FilePath, BS.ByteString)])
          case sequence results of
            Left why -> return (Left why)
            Right nested -> return (Right (concat nested))

-- | Assemble finished envelopes into a library JAR (no entry point)
-- using an optional warm 'PreloadedBootCache'. The entry record is
-- never emitted; pruning needs an executable entry and is refused in
-- library mode.
assembleLibraryEnvelopesPureBytes
  :: String
  -> PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> [PackagedEnvelope]
  -> IO (Either String BS.ByteString)
assembleLibraryEnvelopesPureBytes prefix spec mCache envs =
  case (petjPrune spec, petjBootLinksStoredJar spec) of
    (True, _) ->
      return (Left (prefix ++ "prune needs an executable entry (library JARs link unpruned)"))
    _ -> case envelopesToClassRows True envs of
      Left why -> return (Left (prefix ++ stripSourcePrefix why))
      Right rows -> case mCache of
        Just cache -> return (assembleUserRowsJarCachedBytes cache False rows)
        Nothing -> assembleUserRowsJarBytes libSpec False rows
  where
    libSpec = toEnvelopeAssembleSpec spec envs

-- | Assemble Class-phase product rows (from @-c@ output files or
-- directories) into a JAR using an optional warm
-- 'PreloadedBootCache'. When @requireEntry@ holds (executable link),
-- the rows must carry @META-INF/ghcjvm/entry.json@; otherwise a
-- library JAR with no entry point is linked.
assembleRowsWithBootCachePureBytes
  :: PureEnvelopeToJarSpec
  -> Maybe PreloadedBootCache
  -> Bool
  -> [(FilePath, BS.ByteString)]
  -> IO (Either String BS.ByteString)
assembleRowsWithBootCachePureBytes spec mCache requireEntry rows = do
  pre <- validateEnvelopeSpec spec
  case pre of
    Left why -> return (Left ("pure class-to-jar: " ++ stripSourcePrefix why))
    Right _ -> case mCache of
      Just cache -> return (assembleUserRowsJarCachedBytes cache requireEntry rows)
      Nothing -> assembleUserRowsJarBytes jarSpec requireEntry rows
  where
    jarSpec = ExecutableJarSpec
      { ejsBootArchiveJar = petjBootArchiveJar spec
      , ejsEnvelopes = []
      , ejsEntryModuleName = "Main"
      , ejsEntrySymbol = "main"
      , ejsRtsClassesDir = petjRtsClassesDir spec
      , ejsBcprovJar = petjBcprovJar spec
      , ejsNativeDir = petjNativeDir spec
      , ejsLicensesDir = petjLicensesDir spec
      }

-- ------------------------------------------------------------ Java sources and prebuilt rows

-- | Validate a @-fjvm-target=<N>@ release: digits only and @N >= 25@
-- (the Java 25 baseline; lexicographic comparison is numeric on
-- equal-length digit strings).
parseJvmRelease :: String -> Either String String
parseJvmRelease raw
  | null raw =
      Left "bad -fjvm-target=<N>: empty (want a Java release >= 25, for example -fjvm-target=25)"
  | not (all isDigit raw) =
      Left ("bad -fjvm-target=<N>: not a release number: " ++ raw)
  | length raw == 1 || (length raw == 2 && raw < "25") =
      Left ("bad -fjvm-target=<N>: releases below 25 are refused: " ++ raw)
  | otherwise = Right raw

-- | Compile @.java@ sources for the target VM with @javac
-- @--release <release>@: the classpath carries the RTS jar (or RTS
-- classes directory when the jar is absent), the @-fjvm-cp@ entries
-- and the staged @.jar@\/@.class-dir@ inputs, and the compiled
-- @.class@ files (including @Foo$Bar.class@ inner classes and
-- @pkg/Foo.class@ package rows) are collected under their
-- package-relative paths from an owned @-d@ stage directory.
compileJavaSourcesPure
  :: PureEnvelopeToJarSpec
  -> String
  -> [FilePath]
  -> [FilePath]
  -> [FilePath]
  -> IO (Either String [(FilePath, BS.ByteString)])
compileJavaSourcesPure spec release extraCp stagedInputs javaFiles =
  case parseJvmRelease release of
    Left why -> return (Left ("pure java-to-class: " ++ why))
    Right rel -> case javaFiles of
      [] -> return (Left "pure java-to-class: no .java files given")
      _ -> do
        missingSrc <- findMissingFiles javaFiles
        case missingSrc of
          Just bad -> return (Left ("pure java-to-class: Java source file is missing: " ++ bad))
          Nothing -> do
            mJavac <- findExecutable "javac"
            case mJavac of
              Nothing -> return (Left "pure java-to-class: cannot locate javac on PATH (needed to compile .java inputs)")
              Just javac -> do
                rtsExists <- doesDirectoryExist (petjRtsClassesDir spec)
                if not rtsExists
                  then return (Left ("pure java-to-class: rts dir is missing: " ++ petjRtsClassesDir spec))
                  else do
                    let rtsJar = takeDirectory (petjRtsClassesDir spec) </> "ghc-jvm-rts.jar"
                    rtsJarExists <- doesFileExist rtsJar
                    missingCp <- findMissingPaths extraCp
                    case missingCp of
                      Just bad -> return (Left ("pure java-to-class: -fjvm-cp entry is missing: " ++ bad))
                      Nothing -> do
                        absResult <- forM (javaFiles ++ extraCp ++ stagedInputs) absolutizePath
                        case sequence absResult of
                          Left why -> return (Left ("pure java-to-class: " ++ why))
                          Right absPaths -> do
                            let count = length javaFiles
                                absJava = take count absPaths
                                absRest = drop count absPaths
                                -- See Note [HsCodegenCompileSpeed linear module checks].
                                cpEntries = dedupPreserveOrder
                                  ([rtsJar | rtsJarExists]
                                    ++ [petjRtsClassesDir spec]
                                    ++ absRest)
                                cpArgs = case [p | p <- cpEntries, not (null p)] of
                                  [] -> []
                                  entries -> ["-cp", joinCp entries]
                            bracket mintStage cleanupStage $ \stageDir ->
                              runJavac javac rel cpArgs stageDir absJava
  where
    findMissingFiles :: [FilePath] -> IO (Maybe FilePath)
    findMissingFiles [] = return Nothing
    findMissingFiles (p : rest) = do
      exists <- doesFileExist p
      if exists then findMissingFiles rest else return (Just p)
    findMissingPaths :: [FilePath] -> IO (Maybe FilePath)
    findMissingPaths [] = return Nothing
    findMissingPaths (p : rest) = do
      isFile <- doesFileExist p
      isDir <- doesDirectoryExist p
      if isFile || isDir then findMissingPaths rest else return (Just p)
    absolutizePath :: FilePath -> IO (Either String FilePath)
    absolutizePath p = do
      result <- try (makeAbsolute p) :: IO (Either IOException FilePath)
      case result of
        Left err -> return (Left ("cannot resolve path " ++ p ++ ": " ++ show err))
        Right absPath -> return (Right absPath)
    joinCp :: [FilePath] -> String
    joinCp [] = ""
    joinCp [single] = single
    joinCp (entry : rest) = entry ++ [searchPathSeparator] ++ joinCp rest
    runJavac :: FilePath -> String -> [String] -> FilePath -> [FilePath] -> IO (Either String [(FilePath, BS.ByteString)])
    runJavac javac rel cpArgs stageDir absJava = do
      let args = ["--release", rel] ++ cpArgs ++ ["-d", stageDir] ++ absJava
          cp = (Process.proc javac args)
            { Process.cwd = Just stageDir
            , Process.close_fds = True
            }
      result <- try (Process.readCreateProcessWithExitCode cp "") ::
        IO (Either IOException (ExitCode, String, String))
      case result of
        Left err -> return (Left ("pure java-to-class: javac spawn failed: " ++ show err))
        Right (exitCode, stdoutText, stderrText) -> case exitCode of
          ExitSuccess -> collectJavaClasses stageDir ""
          _ -> return (Left ("pure java-to-class: javac failed: " ++ take 8000
            (stderrText ++ (if null stdoutText then "" else "\n" ++ stdoutText))))
    collectJavaClasses :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
    collectJavaClasses root rel = do
      let dir = if null rel then root else root </> rel
      namesResult <- try (listDirectory dir) :: IO (Either IOException [FilePath])
      case namesResult of
        Left err -> return (Left ("pure java-to-class: cannot list javac output " ++ dir ++ ": " ++ show err))
        Right names -> do
          results <- forM (sort names) $ \name -> do
            let relPath = if null rel then name else rel ++ "/" ++ name
                full = root </> relPath
            isDir <- doesDirectoryExist full
            isFile <- doesFileExist full
            case (isDir, isFile) of
              (True, _) -> collectJavaClasses root relPath
              (False, True)
                | ".class" `isSuffixOf` name -> do
                    bytesResult <- try (BS.readFile full) :: IO (Either IOException BS.ByteString)
                    case bytesResult of
                      Left err -> return (Left ("pure java-to-class: cannot read " ++ full ++ ": " ++ show err) :: Either String [(FilePath, BS.ByteString)])
                      Right bytes -> return (Right [(toUnix relPath, bytes)])
                | otherwise -> return (Left ("pure java-to-class: unexpected javac output (want only .class): " ++ full) :: Either String [(FilePath, BS.ByteString)])
              _ -> return (Left ("pure java-to-class: not a regular file: " ++ full) :: Either String [(FilePath, BS.ByteString)])
          case sequence results of
            Left why -> return (Left why)
            Right nested ->
              let rows = concat nested
              in case [path | (path, _) <- rows, ".class" `isSuffixOf` path] of
                [] -> return (Left "pure java-to-class: javac produced no classes")
                _ -> return (Right rows)
    toUnix = map (\c -> if c == '\\' then '/' else c)

-- | Validate a JVM binary class name from a @.class@ constant pool:
-- nonempty, no leading @/@, no backslash, no NUL, and no @.@ or @..@
-- path segments (so @stock/Vm.class@ with binary name @Vm@ never
-- installs at @stock/Vm.class@).
validateBinaryClassName :: String -> Either String String
validateBinaryClassName name
  | null name = Left "pure class-rows: empty binary class name"
  | '\0' `elem` name = Left "pure class-rows: binary class name carries NUL"
  | '\\' `elem` name = Left "pure class-rows: binary class name carries a backslash"
  | "/" `isPrefixOf` name = Left "pure class-rows: binary class name has a leading slash"
  | any null segs = Left ("pure class-rows: binary class name has an empty segment: " ++ name)
  | any (`elem` [".", ".."]) segs =
      Left ("pure class-rows: binary class name carries . or .. segments: " ++ name)
  | otherwise = Right name
  where
    segs = splitSlash name
    splitSlash [] = [""]
    splitSlash ('/' : rest) = "" : splitSlash rest
    splitSlash (c : rest) = case splitSlash rest of
      piece : pieces -> (c : piece) : pieces
      [] -> [[c]]

-- | Decode a Modified-UTF-8 (@DataInput@\/@CONSTANT_Utf8@) byte
-- string: standard UTF-8 except @0xC0 0x80@ decodes to NUL and
-- 3-byte surrogate units (CESU-8 pairs for supplementary
-- characters) decode, combining adjacent pairs. Overlongs (other
-- than the NUL encoding), truncated sequences and out-of-range
-- code points refuse; lone surrogates pass through (the class-name
-- validator still rejects NUL, so a NUL class name never links).
decodeModifiedUtf8 :: BS.ByteString -> Either String String
decodeModifiedUtf8 bs = combine <$> go 0
  where
    len = BS.length bs
    bad = Left "pure class-rows: bad Utf8 entry"
    go i
      | i >= len = Right []
      | otherwise = do
          let b0 = BS.index bs i
          (c, width) <- decodeAt i b0
          rest <- go (i + width)
          Right (c : rest)
    decodeAt i b0
      | b0 < 0x80 = Right (chr (fromIntegral b0), 1)
      | b0 == 0xC0 = case i + 1 < len && BS.index bs (i + 1) == 0x80 of
          True -> Right ('\0', 2)
          False -> bad
      | b0 >= 0xC2 && b0 <= 0xDF = two i b0 0x1F
      | b0 >= 0xE0 && b0 <= 0xEF = three i b0
      | b0 >= 0xF0 && b0 <= 0xF4 = four i b0
      | otherwise = bad
    cont i j = case i + j < len of
      False -> bad
      True -> do
        let b = BS.index bs (i + j)
        case b >= 0x80 && b <= 0xBF of
          True -> Right (fromIntegral (b .&. 0x3F) :: Int)
          False -> bad
    two i b0 mask = do
      c1 <- cont i 1
      Right (chr (((fromIntegral (b0 .&. mask)) `shiftL` 6) .|. c1), 2)
    three i b0 = do
      c1 <- cont i 1
      c2 <- cont i 2
      let v = ((fromIntegral (b0 .&. 0x0F)) `shiftL` 12) .|. (c1 `shiftL` 6) .|. c2
      case v >= 0x800 || b0 /= 0xE0 of
        True -> Right (chr v, 3)
        False -> bad
    four i b0 = do
      c1 <- cont i 1
      c2 <- cont i 2
      c3 <- cont i 3
      let v = ((fromIntegral (b0 .&. 0x07)) `shiftL` 18)
            .|. (c1 `shiftL` 12) .|. (c2 `shiftL` 6) .|. c3
      case v >= 0x10000 && v <= 0x10FFFF of
        True -> Right (chr v, 4)
        False -> bad
    -- | Combine adjacent CESU-8 surrogate pairs into supplementary
    -- characters; lone surrogates pass through unchanged.
    combine [] = []
    combine [c] = [c]
    combine (hi : lo : rest)
      | isHigh hi && isLow lo =
          chr (0x10000 + ((ord hi - 0xD800) `shiftL` 10) + (ord lo - 0xDC00))
            : combine rest
      | otherwise = hi : combine (lo : rest)
    isHigh c = ord c >= 0xD800 && ord c <= 0xDBFF
    isLow c = ord c >= 0xDC00 && ord c <= 0xDFFF

-- | Big-endian @u2@ at an absolute offset, bounds-checked.
getU16BE :: BS.ByteString -> Int -> Either String Int
getU16BE bs off
  | off < 0 || off + 2 > BS.length bs = Left "pure class-rows: truncated class file"
  | otherwise =
      let hi = fromIntegral (BS.index bs off) :: Int
          lo = fromIntegral (BS.index bs (off + 1)) :: Int
      in Right ((hi `shiftL` 8) .|. lo)

-- | Parse the JVM binary class name from @.class@ bytes: @CAFEBABE@,
-- minor, major, @constant_pool_count@, constant pool tags 1..20,
-- @access_flags@, @this_class@ -> @CONSTANT_Class_info@ ->
-- @CONSTANT_Utf8_info@. Refuses truncated files, bad magic,
-- unsupported tags and unsafe names.
classFileBinaryName :: BS.ByteString -> Either String String
classFileBinaryName bs = do
  case BS.length bs < 10 of
    True -> Left "pure class-rows: not a Java class file (truncated)"
    False -> Right ()
  case (BS.index bs 0, BS.index bs 1, BS.index bs 2, BS.index bs 3) of
    (0xCA, 0xFE, 0xBA, 0xBE) -> Right ()
    _ -> Left "pure class-rows: not a Java class file (bad magic)"
  cpCount <- getU16BE bs 8
  case cpCount >= 2 of
    True -> Right ()
    False -> Left "pure class-rows: bad constant pool count"
  (afterCp, utf8s, classes) <- parsePool 1 10 [] []
  thisIdx <- getU16BE bs (afterCp + 2)
  case thisIdx == 0 of
    True -> Left "pure class-rows: missing this_class"
    False -> Right ()
  nameIdx <- case lookup thisIdx classes of
    Just n -> Right n
    Nothing -> Left "pure class-rows: this_class does not name a class entry"
  rawBytes <- case lookup nameIdx utf8s of
    Just raw -> Right raw
    Nothing -> Left "pure class-rows: class name does not name a Utf8 entry"
  -- Only the class-name entry is decoded (Modified UTF-8, where
  -- @0xC0 0x80@ is NUL and surrogate pairs combine): unrelated
  -- string constants elsewhere in the pool never fail the link.
  rawName <- decodeModifiedUtf8 rawBytes
  validateBinaryClassName rawName
  where
    totalLen = BS.length bs
    parsePool :: Int -> Int -> [(Int, BS.ByteString)] -> [(Int, Int)]
              -> Either String (Int, [(Int, BS.ByteString)], [(Int, Int)])
    parsePool idx off utf8s classes
      | idx >= cpCountAt = Right (off, utf8s, classes)
      | off >= totalLen = Left "pure class-rows: truncated constant pool"
      | otherwise =
          let tag = BS.index bs off
          in case tag of
            1 -> do
              ulen <- getU16BE bs (off + 1)
              case off + 3 + ulen <= totalLen of
                False -> Left "pure class-rows: truncated Utf8 entry"
                True -> do
                  let raw = BS.take ulen (BS.drop (off + 3) bs)
                  parsePool (idx + 1) (off + 3 + ulen) ((idx, raw) : utf8s) classes
            3 -> needBytes 4 idx off utf8s classes
            4 -> needBytes 4 idx off utf8s classes
            5 -> needBytesLong idx off utf8s classes
            6 -> needBytesLong idx off utf8s classes
            7 -> do
              checkLen 3
              nidx <- getU16BE bs (off + 1)
              parsePool (idx + 1) (off + 3) utf8s ((idx, nidx) : classes)
            8 -> needBytes 2 idx off utf8s classes
            9 -> needBytes 4 idx off utf8s classes
            10 -> needBytes 4 idx off utf8s classes
            11 -> needBytes 4 idx off utf8s classes
            12 -> needBytes 4 idx off utf8s classes
            15 -> needBytes 3 idx off utf8s classes
            16 -> needBytes 2 idx off utf8s classes
            17 -> needBytes 4 idx off utf8s classes
            18 -> needBytes 4 idx off utf8s classes
            19 -> needBytes 2 idx off utf8s classes
            20 -> needBytes 2 idx off utf8s classes
            _ -> Left ("pure class-rows: unsupported constant pool tag: " ++ show tag)
      where
        cpCountAt = case getU16BE bs 8 of
          Right n -> n
          Left _ -> 0
        checkLen n = case off + 1 + n <= totalLen of
          True -> Right ()
          False -> Left "pure class-rows: truncated constant pool entry"
        needBytes n idx' off' u c = case off' + 1 + n <= totalLen of
          True -> parsePool (idx' + 1) (off' + 1 + n) u c
          False -> Left "pure class-rows: truncated constant pool entry"
        needBytesLong idx' off' u c = case off' + 9 <= totalLen of
          True -> parsePool (idx' + 2) (off' + 9) u c
          False -> Left "pure class-rows: truncated constant pool entry"

-- | Whether @bs@ carries the ZIP magic (@PK\x03\x04@ for a nonempty
-- archive or @PK\x05\x06@ for an empty one).
hasZipMagic :: BS.ByteString -> Bool
hasZipMagic bs =
  BS.length bs >= 4
    && BS.index bs 0 == 0x50
    && BS.index bs 1 == 0x4B
    && ((BS.index bs 2 == 0x03 && BS.index bs 3 == 0x04)
          || (BS.index bs 2 == 0x05 && BS.index bs 3 == 0x06))

-- | Collect rows from prebuilt @.jar@ inputs: every entry except the
-- manifest the assembler regenerates merges into the linked JAR.
-- @STORED@ entries read directly; when any entry uses @DEFLATE@
-- (method 8) the archive is extracted with the JDK @jar@ tool (or
-- @unzip@) into a temporary directory and the decompressed files are
-- read back, since raw DEFLATE payloads are not class bytes.
collectJarRowsPure :: [FilePath] -> IO (Either String [(FilePath, BS.ByteString)])
collectJarRowsPure [] = return (Right [])
collectJarRowsPure jars = do
  results <- forM jars $ \jar -> do
    bytesResult <- try (BS.readFile jar) :: IO (Either IOException BS.ByteString)
    case bytesResult of
      Left err -> return (Left ("pure jar-to-rows: cannot read " ++ jar ++ ": " ++ show err) :: Either String [(FilePath, BS.ByteString)])
      Right bytes
        | not (hasZipMagic bytes) ->
            return (Left ("pure jar-to-rows: unreadable jar " ++ jar ++ ": bad ZIP magic (want PK\\x03\\x04 or PK\\x05\\x06)") :: Either String [(FilePath, BS.ByteString)])
        | otherwise -> case readZipEntriesRaw bytes of
            Left why -> return (Left ("pure jar-to-rows: unreadable jar " ++ jar ++ ": " ++ why) :: Either String [(FilePath, BS.ByteString)])
            Right entries
              | any (\e -> zerMethod e == 8) entries -> extractJarRows jar
              | otherwise -> return (Right
                  [(zerPath entry, zerPayload entry)
                  | entry <- entries, zerPath entry /= "META-INF/MANIFEST.MF"])
  case sequence results of
    Left why -> return (Left why)
    Right nested ->
      let rows = concat nested
      in case rows of
        [] -> return (Left "pure jar-to-rows: no entries among the .jar inputs")
        _ -> return (Right rows)

-- | Extract a @.jar@ with a @DEFLATE@ entry via @jar xf@ (preferred)
-- or @unzip -q@, then read the decompressed files back.
extractJarRows :: FilePath -> IO (Either String [(FilePath, BS.ByteString)])
extractJarRows jar = do
  mJar <- findExecutable "jar"
  case mJar of
    Just jarExe -> bracket mintStage cleanupStage (runJarXf jarExe)
    Nothing -> do
      mUnzip <- findExecutable "unzip"
      case mUnzip of
        Just unzipExe -> bracket mintStage cleanupStage (runUnzipQ unzipExe)
        Nothing -> return (Left ("pure jar-to-rows: cannot inflate " ++ jar ++ ": neither jar nor unzip is on PATH"))
  where
    runJarXf :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
    runJarXf jarExe stageDir = do
      absResult <- try (makeAbsolute jar) :: IO (Either IOException FilePath)
      case absResult of
        Left err -> return (Left ("pure jar-to-rows: cannot resolve " ++ jar ++ ": " ++ show err))
        Right absJar -> do
          let cp = (Process.proc jarExe ["xf", absJar])
                    { Process.cwd = Just stageDir
                    , Process.close_fds = True
                    }
          res <- try (Process.readCreateProcessWithExitCode cp "") ::
            IO (Either IOException (ExitCode, String, String))
          case res of
            Left err -> return (Left ("pure jar-to-rows: jar xf spawn failed: " ++ show err))
            Right (ExitSuccess, _, _) -> collectStageRows stageDir ""
            Right (_, _, errText) -> return (Left ("pure jar-to-rows: jar xf failed for " ++ jar ++ ": " ++ take 2000 errText))
    runUnzipQ :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
    runUnzipQ unzipExe stageDir = do
      absResult <- try (makeAbsolute jar) :: IO (Either IOException FilePath)
      case absResult of
        Left err -> return (Left ("pure jar-to-rows: cannot resolve " ++ jar ++ ": " ++ show err))
        Right absJar -> do
          let cp = (Process.proc unzipExe ["-q", absJar, "-d", stageDir])
                    { Process.close_fds = True
                    }
          res <- try (Process.readCreateProcessWithExitCode cp "") ::
            IO (Either IOException (ExitCode, String, String))
          case res of
            Left err -> return (Left ("pure jar-to-rows: unzip spawn failed: " ++ show err))
            Right (ExitSuccess, _, _) -> collectStageRows stageDir ""
            Right (_, _, errText) -> return (Left ("pure jar-to-rows: unzip failed for " ++ jar ++ ": " ++ take 2000 errText))

-- | Recursively collect files under a jar extraction stage as
-- @(unixRel, bytes)@ pairs, skipping the manifest the assembler
-- regenerates.
collectStageRows :: FilePath -> FilePath -> IO (Either String [(FilePath, BS.ByteString)])
collectStageRows root rel = do
  let dir = if null rel then root else root </> rel
  namesResult <- try (listDirectory dir) :: IO (Either IOException [FilePath])
  case namesResult of
    Left err -> return (Left ("pure jar-to-rows: cannot list extracted jar " ++ dir ++ ": " ++ show err))
    Right names -> do
      results <- forM (sort names) $ \name -> do
        let relPath = if null rel then name else rel ++ "/" ++ name
            full = root </> relPath
        isDir <- doesDirectoryExist full
        isFile <- doesFileExist full
        case (isDir, isFile) of
          (True, _) -> collectStageRows root relPath
          (False, True)
            | relPath == "META-INF/MANIFEST.MF" -> return (Right [])
            | otherwise -> do
                bytesResult <- try (BS.readFile full) :: IO (Either IOException BS.ByteString)
                case bytesResult of
                  Left err -> return (Left ("pure jar-to-rows: cannot read extracted " ++ full ++ ": " ++ show err) :: Either String [(FilePath, BS.ByteString)])
                  Right bytes -> return (Right [(toUnix relPath, bytes)])
          _ -> return (Left ("pure jar-to-rows: not a regular file: " ++ full) :: Either String [(FilePath, BS.ByteString)])
      case sequence results of
        Left why -> return (Left why)
        Right nested -> return (Right (concat nested))
  where
    toUnix = map (\c -> if c == '\\' then '/' else c)

-- | Read prebuilt @.class@ rows (@(rowPath, diskPath)@ pairs, for
-- example @jvm-sources@ entries resolved relative to their @.cabal@
-- file): every entry must carry @CAFEBABE@ and is installed at its
-- internal binary class path (@\<binary\>.class@), never at the
-- source-tree relative path.
readPrebuiltClassRowsPure :: [(FilePath, FilePath)] -> IO (Either String [(FilePath, BS.ByteString)])
readPrebuiltClassRowsPure [] = return (Right [])
readPrebuiltClassRowsPure pairs = do
  results <- forM pairs $ \(rowPath, diskPath) -> do
    bytesResult <- try (BS.readFile diskPath) :: IO (Either IOException BS.ByteString)
    case bytesResult of
      Left err -> return (Left ("pure class-rows: cannot read " ++ diskPath ++ ": " ++ show err) :: Either String (FilePath, BS.ByteString))
      Right bytes -> case classFileBinaryName bytes of
        Left why -> return (Left (why ++ " (" ++ diskPath ++ ", requested as " ++ rowPath ++ ")") :: Either String (FilePath, BS.ByteString))
        Right binary -> return (Right (binary ++ ".class", bytes))
  return (sequence results)

-- ------------------------------------------------------------ content-addressed artifact engine
--
-- Wave 18 Track W18-2a: the canonical-bytes lane of the warm
-- @.jstg -> .jar@ module artifact cache. 'jstgArtifactKey' digests
-- @(compilerVersion, codegen-relevant flags, canonical .jstg bytes)@
-- into a 128-bit FNV-1a key (two 64-bit lanes over distinct offset
-- bases, 32 lowercase hex digits): identical inputs hash
-- identically, so repeated compilations of unchanged modules return
-- byte-identical artifacts. The cross-request memory index with LRU
-- bounds lives in 'PureCompilerDaemon' (which fronts this engine);
-- the disk spill below is best-effort and pruned when its key leaves
-- that memory index.

-- | Content key for canonical module inputs: 128-bit FNV-1a over
-- @(version, NUL, flags, NUL, canonical .jstg bytes)@.
--
-- Note [HsCodegenCompileSpeed allocation-free artifact keys]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The two 64-bit FNV-1a lanes range over @(version, NUL, flags,
-- NUL, canonical bytes)@, which used to be concatenated into one
-- temporary buffer (copying the whole canonical document) before
-- hashing. Instead 'foldPieces' folds each lane over the pieces in
-- order, which yields the identical digest with no intermediate
-- allocation: FNV-1a over a concatenation is exactly the
-- sequential fold over its pieces. Multi-module cache-key traffic
-- thus hashes each document once, in place.
-- See Note [HsCodegenCompileSpeed allocation-free artifact keys]
-- at 'jstgArtifactKey'.
jstgArtifactKey :: String -> [String] -> BS.ByteString -> String
jstgArtifactKey version flags canonicalBytes =
  let h1 = foldPieces 14695981039346656037
      h2 = foldPieces (14695981039346656037 `xor` 0x9e3779b97f4a7c15)
  in fnvHex h1 ++ fnvHex h2
  where
    utf8 s = case encodeUtf8 s of
      Right b -> b
      Left _ -> BS.empty
    -- See Note [HsCodegenCompileSpeed allocation-free artifact keys].
    foldPieces :: Word64 -> Word64
    foldPieces basis =
      let a0 = goBytes step basis (utf8 version)
          a1 = step a0 0
          a2 = goBytes step a1 (utf8 (unlines flags))
          a3 = step a2 0
      in goBytes step a3 canonicalBytes
    -- Total strict tail recursion over the input bytes (INV-QUAL-004):
    -- both 'BS.uncons' outcomes are named, the accumulator is
    -- 'seq'-forced, and no partial fold remains.
    goBytes :: (Word64 -> Word8 -> Word64) -> Word64 -> BS.ByteString -> Word64
    goBytes f acc bytes =
      case BS.uncons bytes of
        Nothing -> acc
        Just (b, rest) ->
          let acc' = f acc b
          in acc' `seq` goBytes f acc' rest
    step :: Word64 -> Word8 -> Word64
    step acc b = (acc `xor` fromIntegral b) * 1099511628211
    fnvHex :: Word64 -> String
    fnvHex h = [hexNybble ((h `shiftR` s) .&. 0xf) | s <- [60, 56 .. 0]]
    hexNybble :: Word64 -> Char
    hexNybble n
      | d < 10 = toEnum (fromEnum '0' + fromIntegral d)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral d - 10)
      where
        d = n .&. 0xf

-- | Disk path for one artifact key. Keys are 32 hex digits, so the
-- name is path-safe by construction.
moduleArtifactDiskPath :: FilePath -> String -> FilePath
moduleArtifactDiskPath dir key = dir </> ("w18-artifact-" ++ key ++ ".jar")

-- | Read one spilled artifact. Any failure (missing file, short
-- read) is 'Nothing': the caller falls through to a fresh build.
readModuleArtifactDisk :: FilePath -> String -> IO (Maybe BS.ByteString)
readModuleArtifactDisk dir key = do
  let path = moduleArtifactDiskPath dir key
  exists <- doesFileExist path
  if not exists
    then return Nothing
    else do
      raw <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case raw of
        Left _ -> return Nothing
        Right bs -> return (Just bs)

-- | Spill one artifact to disk atomically (temporary file plus
-- rename). Any failure is swallowed: disk is best-effort only.
writeModuleArtifactDisk :: FilePath -> String -> BS.ByteString -> IO ()
writeModuleArtifactDisk dir key bytes = do
  res <- try go :: IO (Either IOException ())
  case res of
    Left _ -> return ()
    Right () -> return ()
  where
    go :: IO ()
    go = do
      createDirectoryIfMissing True dir
      let path = moduleArtifactDiskPath dir key
          tmp = path ++ ".tmp"
      BS.writeFile tmp bytes
      renameFile tmp path

-- ------------------------------------------------- MSTG 3.0 pure JVM backend

-- | The driver flag selecting the pure JVM backend: MSTG-phase
-- inputs are driven through the unified pipeline and linked
-- straight to an executable JAR with no host tool on the path.
-- Shared with the driver CLI so both sides accept the identical
-- spelling.
pureJvmBackendFlag :: String
pureJvmBackendFlag = "--pure-jvm-backend"

-- | One linked pure-backend program: the executable JAR bytes, the
-- binary name of the entry main class (the jar manifest
-- @Main-Class@), the linked module names in link order (entry
-- module first), and the driven artifacts the output flags
-- request (@--mstg-out@\/@--bmstg-out@\/dumps).
data PureJvmBackendLink = PureJvmBackendLink
  { pjblJar :: !BS.ByteString
  , pjblMainClass :: !String
  , pjblModules :: ![String]
  , pjblDrive :: !MstgDriveResult
  } deriving (Show, Eq)

-- | Resolve the runnable entry of one driven module: the unique
-- top-level nullary @Int@ closure. Zero or ambiguous candidates
-- are refused, so a library-shaped module can never silently gain
-- a main.
resolvePureJvmEntry :: MstgModule -> Either String String
resolvePureJvmEntry mm =
  case
    [ miName (binderIdent binder)
    | MBindGroup _ binds <- mstgItems mm
    , MstgBind binder rhs <- binds
    , isEntry binder rhs
    ] of
    [entry] -> Right entry
    [] ->
      Left
        ( "pure jvm-backend: no nullary Int entry in module "
            ++ mstgName mm
            ++ " (want exactly one nullary Int closure)"
        )
    names ->
      Left
        ( "pure jvm-backend: ambiguous nullary Int entries in module "
            ++ mstgName mm
            ++ ": "
            ++ intercalate "," names
        )
  where
    isEntry binder rhs = case rhs of
      MClosure _ _ _ [] _ (Just [rep]) _ ->
        binderReps binder == [MstgRep "int"] && repSpelling rep == "int"
      _ -> False

-- | Multi-module JVM link over driven MSTG modules: every unit
-- lowers through 'MstgBridge.toJstgDoc', then all documents compile
-- jointly through 'MstgToJvmClass.compileOneModule' over the
-- cross-module globals table ('MstgToJvmClass.buildGlobals'), so a
-- module-qualified application head (@Lib.add7@) resolves to the
-- defining module's worker instead of the caller's zero-stub
-- external (see Note [W297 Cross-Module Pure JVM Link]). The
-- first unit carries the entry; class names keep the
-- single-module shape (@bridge\/\<Module\>Main@ via
-- 'MstgToJvmClass.jvmMainClassName'), so the entry unit's class
-- remains the jar manifest @Main-Class@. Same-named classes with
-- differing bytes are refused; byte-identical duplicates (shared
-- runtime data classes) merge silently.
jvmLinkDrivenModules :: [(MstgModule, String, [Integer])] -> Either String JvmProgram
jvmLinkDrivenModules [] = Left "pure jvm-backend: no modules to link"
jvmLinkDrivenModules ((entryMm, entry, entryArgs) : rest) = do
  entryDoc <- withModuleLabel entryMm (toJstgDoc entryMm)
  restDocs <- mapM (\(mm, _, _) -> withModuleLabel mm (toJstgDoc mm)) rest
  let docs = entryDoc : restDocs
  globals <- buildGlobals jvmMainClassName docs
  parts <- mapM (compileOneModule globals jvmMainClassName (astModule entryDoc) entry entryArgs) docs
  _ <-
    if Set.size (Set.fromList [name | (name, _, _) <- parts]) == length parts
      then Right ()
      else Left "pure jvm-backend: duplicate sanitized module class"
  merged <-
    mergeJvmClasses
      ([(name, bytes) | (name, bytes, _) <- parts]
        ++ concat [extras | (_, _, extras) <- parts]
        ++ pureRtsClasses
        ++ hsXStackClasses
        ++ forkRunnerClasses
        ++ hsThreadClasses)
  Right (JvmProgram (jvmMainClassName entryDoc) merged)
  where
    withModuleLabel mm =
      either (Left . (("pure jvm-backend (" ++ mstgName mm ++ "): ") ++)) Right

-- | Deterministic class merge by binary name (sorted by name via
-- the map): byte-identical duplicates merge, conflicts refuse.
-- Twin of the emitter's internal merge in 'MstgToJvmClass'.
mergeJvmClasses :: [(String, BS.ByteString)] -> Either String [(String, BS.ByteString)]
mergeJvmClasses pairs = mapM check (Map.toList (foldr insert Map.empty pairs))
  where
    insert (name, bytes) table = Map.insertWith (++) name [bytes] table
    check (name, []) = Left ("pure jvm-backend: empty class group " ++ name)
    check (name, bytes : rest)
      | all (== bytes) rest = Right (name, bytes)
      | otherwise =
          Left ("pure jvm-backend: conflicting class bytes for " ++ name)

-- Note [W297 Cross-Module Pure JVM Link]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pure backend used to compile each module standalone
-- ('jvmCompileDoc') and merge the resulting programs: a
-- module-qualified call such as @Lib.add7 35@ from @Main@ then
-- resolved to @Main@'s own external stub, which returns the type
-- default, so cross-module computations silently evaluated to
-- zero. Compiling jointly over 'buildGlobals' (the
-- 'jvmCompileModules' recipe) resolves the qualified head to the
-- defining module's static worker. The namer stays
-- 'jvmMainClassName' rather than the multi-module
-- @bridge\/\<Module\>@ namer, preserving the single-module class
-- names and manifest entries existing callers pin.
-- See Note [W297 Cross-Module Pure JVM Link].

-- | Drive MSTG-phase inputs and link them straight to an
-- executable JAR: decode ('decodeDriverInput'), fail-closed lint,
-- selected passes ('runDriverOpt'), lowering ('drivenToJstg'),
-- entry resolution, JVM emission ('jvmLinkDrivenModules') and jar
-- assembly. Pure Haskell plus the archive writer: no host tool
-- runs on this path by construction (see the static audit in
-- @MstgPhase0CutoverCheck@).
compilePureJvmBackend
  :: MstgDriverRequest
  -> [(FilePath, BS.ByteString, InputFormat)]
  -> Either String PureJvmBackendLink
compilePureJvmBackend req labeled = do
  triples <- mapM driveOne labeled
  let mods = [mstgName (drivenPost driven) | (driven, _) <- triples]
  -- See Note [HsCodegenCompileSpeed linear module checks].
  case hasNoDupModules mods of
    False -> Left "pure jvm-backend: duplicate module across MSTG documents"
    True -> do
      _ <- checkUniformDrivenTarget triples
      units <- mapM toUnit triples
      ordered <- orderEntryFirst units
      prog <- jvmLinkDrivenModules ordered
      jar <- withNoLabel (jvmAssembleJar prog)
      Right
        ( PureJvmBackendLink
            jar
            (jvmMainClass prog)
            [mstgName mm | (mm, _, _) <- ordered]
            (driveArtifacts triples)
        )
  where
    -- The pipeline options mirror 'driveMstgLabeled' exactly: an
    -- absent @--opt-mstg@ flag means identity lowering (zero
    -- passes), and lint stays fail-closed exactly when requested.
    drvOpts =
      defaultDriverOptions
        { drvOptPasses = case mdrOptPasses req of
            Nothing -> Just (Just [])
            Just sel -> Just sel
        , drvLint = mdrLint req
        , drvTarget = jvm25Profile
        }
    driveOne (label, bytes, format) = do
      pre <- withLabel label (decodeDriverInput jvm25Profile format bytes)
      _ <- case mdrLint req of
        True -> withLintLabel label (lintModule pre)
        False -> Right ()
      driven <- case runDriverOpt drvOpts pre of
        Left errs -> Left (label ++ ": " ++ renderLintErrors errs)
        Right driven -> Right driven
      doc <- withLabel label (drivenToJstg driven)
      Right (driven, doc)
    -- Entry resolution happens once, on the entry module only
    -- (see Note [W297 Pure JVM Backend Entry Resolution] below):
    -- the sole module of a single-module link, or the unique
    -- @Main@ module of a multi-module link. Helper modules keep
    -- their own nullary-Int entry when they have one (the
    -- standalone-compile shape 'jvmLinkDrivenModules' preserves)
    -- and otherwise fall back to their first top-level binder.
    toUnit (driven, _doc) =
      Right (mstgName (drivenPost driven), drivenPost driven)
    orderEntryFirst units = case units of
      [] -> Left "pure jvm-backend: no modules to link"
      [(_, mm)] -> do
        entry <- resolveEntryModule mm
        Right [(mm, entry, [])]
      _ -> case [mm | (name, mm) <- units, name == "Main"] of
        [entryMm] -> do
          entry <- resolveEntryModule entryMm
          helpers <- mapM helperUnit [(n, m) | (n, m) <- units, n /= "Main"]
          Right ((entryMm, entry, []) : helpers)
        _ ->
          Left
            "pure jvm-backend: multi-module link wants exactly one Main module carrying the entry"
    resolveEntryModule mm =
      either (Left . ((mstgName mm ++ ": ") ++)) Right (resolvePureJvmEntry mm)
    helperUnit (_, mm) = case resolvePureJvmEntry mm of
      Right entry -> Right (mm, entry, [])
      Left _ -> case firstTopEntry mm of
        Just (entry, args) -> Right (mm, entry, args)
        Nothing ->
          Left
            ("pure jvm-backend: no top-level bindings in helper module "
              ++ mstgName mm)
    -- First top-level binder with zero baked arguments of its
    -- closure arity: the synthetic helper @main@ generated by the
    -- per-module emitter is never the jar entry (the entry module
    -- is first), so only its shape matters, not its result.
    firstTopEntry mm = go (mstgItems mm)
      where
        go [] = Nothing
        go (MBindGroup _ (MstgBind binder rhs : _) : _) =
          Just (miName (binderIdent binder), replicate (closureArity rhs) 0)
        go (_ : rest) = go rest
        closureArity rhs = case rhs of
          MClosure _ _ _ params _ _ _ -> length params
          _ -> 0
    -- Twin of 'UnifiedMultiTargetLink.checkUniformModuleTarget'
    -- (and the pipeline's uniform-target check): distinct
    -- non-empty MSTG targets refuse rather than emit a JVM object
    -- from another leg's bytes. See Note [W297 Pure JVM Backend
    -- Entry Resolution].
    checkUniformDrivenTarget triples = case distinctTargets of
      (_ : _ : _) ->
        Left
          ("pure jvm-backend: cross-target object mismatch: input modules disagree on MSTG target "
            ++ intercalate " vs " distinctTargets
            ++ " (refusing rather than mixing objects across ABI profiles)")
      _ -> Right ()
      where
        distinctTargets =
          nubSorted
            [ mstgTarget (drivenPost driven)
            | (driven, _) <- triples
            , not (null (mstgTarget (drivenPost driven)))
            ]
        nubSorted = foldr (\x acc -> if x `elem` acc then acc else sort (x : acc)) []
    driveArtifacts triples =
      MstgDriveResult
        [ MstgDrivenInput
            (mstgName (drivenPost driven))
            (writeAstDocBytes doc)
            (if hasMstgOut then freezeText (drivenPost driven) else BS.empty)
            (if hasBmstgOut then freezeBinary (drivenPost driven) else BS.empty)
            (if mdrDumpRaw req then freezeText (drivenPre driven) else BS.empty)
        | (driven, doc) <- triples
        ]
        [ (mstgName (drivenPost driven) <.> "mstg", freezeText (drivenPost driven))
        | (driven, _) <- triples
        , hasMstgOut
        ]
        [ (mstgName (drivenPost driven) <.> "bmstg", freezeBinary (drivenPost driven))
        | (driven, _) <- triples
        , hasBmstgOut
        ]
        ( [ (mstgName (drivenPost driven) <.> "dump-mstg-raw", freezeText (drivenPre driven))
          | (driven, _) <- triples
          , mdrDumpRaw req
          ]
            ++ [ (mstgName (drivenPost driven) <.> "dump-mstg", freezeText (drivenPost driven))
               | (driven, _) <- triples
               , mdrDump req
               ]
        )
      where
        hasMstgOut = case mdrMstgOut req of
          Nothing -> False
          Just _ -> True
        hasBmstgOut = case mdrBmstgOut req of
          Nothing -> False
          Just _ -> True
    withLabel label = either (Left . ((label ++ ": ") ++)) Right
    withLintLabel label =
      either (Left . (((label ++ ": ") ++) . renderLintErrors)) Right
    withNoLabel = either (Left . (("pure jvm-backend: " ++) )) Right

-- Note [W297 Pure JVM Backend Entry Resolution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pure JVM backend used to resolve a nullary-Int entry in
-- every input module, so a real multi-module program whose helper
-- modules bind only functions (no entry of their own) was refused
-- before linking. Entry resolution now happens once, on the entry
-- module only (the sole module, or the unique @Main@), mirroring
-- 'UnifiedMultiTargetLink.resolveEntry' and the pipeline's
-- single-preparation contract: helpers keep their own entry when
-- they have one and otherwise fall back to their first top-level
-- binder with zero baked arguments. The uniform-target refusal
-- above is the twin of 'checkUniformModuleTarget' in the link.
-- See Note [W297 Pure JVM Backend Entry Resolution].
