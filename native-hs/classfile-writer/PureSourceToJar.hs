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
module PureSourceToJar
  ( PureSourceToJarSpec (..)
  , compileSourceToJarPure
  , compileSourceToJarPureBytes
  ) where

import qualified Data.ByteString as BS
import Control.Exception (IOException, bracket, try)
import System.Directory
  ( createDirectory
  , doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , makeAbsolute
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeFileName)
import System.IO (hClose, openTempFile)
import qualified System.Process as Process
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)
import EnvelopePackager (PackagedEnvelope, helloPackagedEnvelope)
import ExecutableJarAssembler
  ( ExecutableJarSpec (..)
  , assembleExecutableJar
  , assembleExecutableJarBytes
  )
import JarWriter (decodeNameBytes)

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
                          ["--jstg-out", stageDir, "-O1", "-no-link", "-outputdir", stageDir, absSrc])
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

-- | Compile @srcHs@ to a standalone executable JAR at @outJar@ in a
-- fresh staging directory that is removed unconditionally.
compileSourceToJarPure :: PureSourceToJarSpec -> FilePath -> FilePath -> IO (Either String ())
compileSourceToJarPure spec srcHs outJar = do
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
            Right env -> assembleExecutableJar (toAssembleSpec spec env) outJar
