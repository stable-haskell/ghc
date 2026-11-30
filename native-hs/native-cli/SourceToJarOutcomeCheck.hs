-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Freshly build the existing echo/uncaught/exit7 Haskell fixtures through
-- the native SourceToJar API. Runtime/native outcome comparison is separate.
-- Args: INSTALL_HOME C_SUPERVISOR PINNED_SHA256SUM REPOSITORY FRESH_OWNED_DIR.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (DrainOutcome (..))
import Control.Exception (IOException, catch)
import Control.Monad (filterM, forM_, unless)
import Data.Char (chr)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import GHC.Clock (getMonotonicTime)
import InstalledResources
import Jstg.Json (parseJson)
import Pipeline (defaultMaxJstgBytes)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SourceToJar (JarRequest (..), JarSuccess (..), runSourceToJar)
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory (copyFile, createDirectory, getFileSize, listDirectory)
import System.Environment (getArgs)
import System.FilePath ((</>), takeDirectory)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Posix.IO (FdOption (CloseOnExec), queryFdOption)
import System.Posix.Types (Fd)
import System.Timeout (timeout)

assert :: String -> Bool -> IO ()
assert name ok = unless ok (ioError (userError name))

fds :: IO [Fd]
fds = filterM open [0..511]
  where
    open fd = catch (queryFdOption fd CloseOnExec >> return True) absent
    absent :: IOException -> IO Bool
    absent _ = return False

digestWith :: FilePath -> FilePath -> FilePath -> IO (Either String String)
digestWith supervisor sha path = do
  got <- runCaptured (SupervisedRequest supervisor sha ["--",path] 10 5 15)
    (CaptureCaps 4096 8192 4096 8192)
  case (coProc got,coStdout got,coStderr got) of
    (ProcOk,Right out,Right err)
      | doEOF out && doEOF err && not (doCapped out) && not (doCapped err)
        && bytes (doKept err) == "supervisor: tool-terminal si_code si_status 1 0\n" ->
          case words (bytes (doKept out)) of
            hash : _ | length hash == 64 && all (`elem` "0123456789abcdef") hash -> return (Right hash)
            _ -> return (Left ("malformed sha256sum output: " ++ show got))
    _ -> return (Left ("sha256sum failed: " ++ show got))
  where
    bytes = map (chr . fromIntegral)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [home,supervisor,sha,repository,owned] -> check home supervisor sha repository owned
    _ -> ioError (userError "expected INSTALL_HOME C_SUPERVISOR SHA256SUM REPOSITORY FRESH_OWNED_DIR")

check :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
check home supervisor sha repository owned = do
  createDirectory owned
  discovered <- discoverInstalledResources (Just home)
  resources <- case discovered of Left why -> ioError (userError (show why)); Right value -> return value
  let schemaPath = validatorSchema (discoveredLayout resources)
      expectedDigests = length (digestRequests resources)
  assert "actual pinned install profile" (length (bootDocs resources) == 207 && expectedDigests == 217)
  boundSchema <- digestWith supervisor sha schemaPath
  assert "exact installed schema binding" (boundSchema == Right schemaSha256)
  input <- readBoundedInput 1048576 schemaPath
  schema <- case input of
    Left why -> ioError (userError (show why))
    Right value -> case parseJson (decodedText value) of Left why -> ioError (userError why); Right doc -> return doc
  writeFile (owned </> "initial-discovery-obligations.txt") (show (pendingChecks resources) ++ "\n")
  count <- newIORef (0 :: Int)
  let provider path = do
        modifyIORef' count (+1)
        value <- digestWith supervisor sha path
        appendFile (owned </> "digest-observations.txt") (show (path,value) ++ "\n")
        return value
      fixtureRoot = repository </> "tests/e2e/fixtures/jarhello"
      programs = [("echo","echo/EchoMain.hs"), ("uncaught","uncaught/UncaughtMain.hs"), ("exit7","exit7/Exit7Main.hs")]
  beforeFds <- fds
  forM_ programs $ \(name,relative) -> do
    let work = owned </> name
        source = work </> "Main.hs"
        output = work </> (name ++ ".jar")
    createDirectory work
    copyFile (fixtureRoot </> relative) source
    before <- readIORef count
    start <- getMonotonicTime
    result <- timeout (300 * 1000000) (runSourceToJar JarRequest
      { jrHome = Just home, jrDigestProvider = Just provider
      , jrSchema = schema, jrMaxJstgBytes = defaultMaxJstgBytes
      , jrSupervisor = supervisor, jrTimeoutSecs = 120, jrCpuSecs = 60
      , jrCaps = CaptureCaps 1048576 4194304 1048576 4194304
      , jrSource = source, jrSourceDisplay = source, jrDriverCwd = takeDirectory source, jrOutput = output, jrOpt = "-O1", jrPrune = False, jrFrontendChecks = [], jrSaveMainJstg = Nothing, jrCompileOnly = False, jrExtraSources = [], jrFrontendArgs = [], jrOutputDir = Nothing, jrHidir = Nothing, jrOdir = Nothing, jrHiedir = Nothing, jrOutputExplicit = False })
    end <- getMonotonicTime
    after <- readIORef count
    writeFile (owned </> (name ++ ".outcome.txt")) (show result ++ "\n")
    putStrLn (name ++ " seconds=" ++ show (end-start) ++ " digestCalls=" ++ show (after-before) ++ " outcome=" ++ show result)
    assert (name ++ ": exact resource hashes reached real source stages") (after-before == expectedDigests)
    receipt <- case result of
      Just (Right value) -> return value
      _ -> ioError (userError (name ++ ": fresh source-to-JAR build failed: " ++ show result))
    size <- getFileSize output
    assert (name ++ ": published receipt") (jsOutput receipt == output && jsBytes receipt == size && size > 0 && jsJstgBytes receipt > 0)
    names <- listDirectory work
    assert (name ++ ": owned staging fully removed") (sort names == ["Main.hs",name ++ ".jar"])
  afterFds <- fds
  assert "no descriptors leak across three outcome-source builds" (beforeFds == afterFds)
  writeFile (owned </> "fd-observations.txt") (show (beforeFds,afterFds) ++ "\n")
  putStrLn "PASS 3 fresh native SourceToJar outcome products; independent native/copy-JAR runtime comparison REQUIRED"
