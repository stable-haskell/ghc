-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | LIVE source -> qualified FE -> new JSTG -> native admission -> publish.
-- Args: actual INSTALL_HOME C_SUPERVISOR PINNED_SHA256SUM FIXTURES OWNED_DIR.
-- Build against the CURRENT parent modules read-only. The test never changes
-- an installed layout, consumer, validator or oracle. Fault wrappers below
-- are TEST ONLY negative legs, explicitly distinct from the direct-C positive.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (DrainOutcome (..))
import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, readMVar, threadDelay)
import Control.Exception (AsyncException (ThreadKilled), IOException, SomeException, bracket, catch, fromException, throwIO, try)
import Control.Monad (filterM, forM_, unless)
import qualified Data.ByteString as BS
import Data.Char (chr)
import Data.IORef (newIORef, modifyIORef', readIORef)
import GHC.Clock (getMonotonicTime)
import InstalledResources
import Jstg.Json (JVal (..), parseJson)
import Pipeline
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..), buildSupervisorArgv)
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory (copyFile, createDirectory, createDirectoryIfMissing, doesFileExist, listDirectory)
import System.Environment (getArgs, setEnv)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.IO.Error (isDoesNotExistError)
import System.Posix.IO (FdOption (CloseOnExec), queryFdOption)
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Types (Fd, ProcessID)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Validate (Verdict (..))

assert :: String -> Bool -> IO ()
assert label ok = unless ok (ioError (userError label))

bounded :: String -> Int -> IO a -> IO a
bounded label seconds action = do
  result <- timeout (seconds * 1000000) action
  case result of
    Just value -> return value
    Nothing -> ioError (userError (label ++ ": exceeded bound"))

fds :: IO [Fd]
fds = filterM open [0..511]
  where
    open fd = catch (queryFdOption fd CloseOnExec >> return True) absent
    absent :: IOException -> IO Bool
    absent _ = return False

-- Signal zero is an existence probe only. EPERM is never called absence.
gone :: ProcessID -> IO Bool
gone pid = catch (signalProcess nullSignal pid >> return False) absent
  where
    absent :: IOException -> IO Bool
    absent err = if isDoesNotExistError err then return True else throwIO err

waitFile :: FilePath -> IO ()
waitFile path = bounded ("marker " ++ path) 90 loop
  where
    loop = do
      exists <- doesFileExist path
      if exists then return () else threadDelay 10000 >> loop

terminal :: String
terminal = "supervisor: tool-terminal si_code si_status 1 0\n"

-- Established pinned sha256sum executes through the EXISTING capture/C seam.
-- No handwritten hash, manifest-as-PASS provider, or integrity cache exists.
digestWith :: FilePath -> FilePath -> FilePath -> IO (Either String String)
digestWith supervisor shaTool path = do
  outcome <- runCaptured (SupervisedRequest supervisor shaTool ["--",path] 10 5 15)
    (CaptureCaps 4096 8192 4096 8192)
  case (coProc outcome, coStdout outcome, coStderr outcome) of
    (ProcOk, Right out, Right err)
      | doEOF out && doEOF err && not (doCapped out) && not (doCapped err)
        && map (chr . fromIntegral) (doKept err) == terminal ->
          case words (map (chr . fromIntegral) (doKept out)) of
            hash : _ | length hash == 64 && all (`elem` "0123456789abcdef") hash -> return (Right hash)
            _ -> return (Left ("sha256sum output malformed for " ++ path ++ ": " ++ show outcome))
    _ -> return (Left ("sha256sum failed for " ++ path ++ ": " ++ show outcome))

-- Acceptance marker only: no duplicate validator or second product pipeline.
freshId :: JVal -> Bool
freshId (JObj fields) =
  (lookup "unit" fields == Just (JStr "main")
    && lookup "module" fields == Just (JStr "Main")
    && lookup "name" fields == Just (JStr "$wpipelineFreshWorker")
    && lookup "ns" fields == Just (JStr "v")) || any (freshId . snd) fields
freshId (JArr values) = any freshId values
freshId _ = False

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [home, supervisor, shaTool, fixtures, owned] -> check home supervisor shaTool fixtures owned
    _ -> ioError (userError "expected INSTALL_HOME C_SUPERVISOR PINNED_SHA256SUM FIXTURES OWNED_DIR")

check :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
check home supervisor shaTool fixtures owned = do
  createDirectory owned
  discovered <- discoverInstalledResources (Just home)
  disco <- case discovered of Left why -> ioError (userError (show why)); Right value -> return value
  let layout = discoveredLayout disco
      frontend = frontendExe layout
      expectedDigests = length (digestRequests disco)
      publish = owned </> "published.jstg.json"
      caps = CaptureCaps 1048576 4194304 1048576 4194304
  assert "actual installed discovery has pending production obligations" (expectedDigests > 0 && not (null (pendingChecks disco)))
  warmHash <- digestWith supervisor shaTool (validatorSchema layout)
  assert "exact installed schema binding" (warmHash == Right schemaSha256)
  schemaInput <- readBoundedInput 1048576 (validatorSchema layout)
  schema <- case schemaInput of
    Left why -> ioError (userError (show why))
    Right value -> case parseJson (decodedText value) of Left why -> ioError (userError why); Right doc -> return doc
  count <- newIORef (0 :: Int)
  let provider path = do
        modifyIORef' count (+1)
        value <- digestWith supervisor shaTool path
        appendFile (owned </> "digest-observations.txt") (show (path,value) ++ "\n")
        return value
      prepare name source = do
        let directory = owned </> name
        forM_ ["source","jstg","ghc"] (createDirectoryIfMissing True . (directory </>))
        copyFile (fixtures </> source) (directory </> "source/Main.hs")
        let args = ["--jstg-out",directory </> "jstg","-O1","-no-link","-no-user-package-db","-package-env","-","-outputdir",directory </> "ghc","-i" ++ directory </> "source",directory </> "source/Main.hs"]
            req = PipelineRequest (Just home) (Just provider)
              (SupervisedRequest supervisor frontend args 20 20 30) caps
              (directory </> "jstg/Main.jstg.json") defaultMaxJstgBytes schema publish Nothing
        return (directory,req)
      run name req = do
        before <- readIORef count
        start <- getMonotonicTime
        outcome <- bounded name 150 (runPipeline req)
        end <- getMonotonicTime
        after <- readIORef count
        writeFile (owned </> (name ++ ".outcome.txt")) (show outcome ++ "\n")
        putStrLn (name ++ " seconds=" ++ show (end-start) ++ " digestCalls=" ++ show (after-before) ++ " outcome=" ++ show outcome)
        assert (name ++ ": reached integrity/admission before claimed stage") (after-before == expectedDigests)
        return outcome
      preserved bytes = do
        actual <- BS.readFile publish
        assert "previous publication stays byte-identical after refusal/cancel" (actual == bytes)
  beforeFds <- fds
  (_,positive) <- prepare "fresh-source" "Main.hs"
  assert "positive JSTG did not exist before invocation" . not =<< doesFileExist (plJstgOut positive)
  result <- run "fresh-source" positive
  case result of
    Left why -> ioError (userError ("fresh genuine frontend refused: " ++ show why))
    Right receipt -> do
      raw <- BS.readFile (plJstgOut positive)
      published <- BS.readFile publish
      assert "publish is exact admitted fresh bytes" (raw == published && not (BS.null raw))
      assert "receipt carries all pending production obligations" (psCarriedObligations receipt == pendingChecks disco && not (null (psCarriedObligations receipt)))
      assert "receipt binds actual digest count/tool/output/argv" (psDigestCount receipt == expectedDigests && psTool receipt == frontend && psPublish receipt == publish && Right (psArgv receipt) == buildSupervisorArgv (plFrontend positive) && psJstgBytes receipt == BS.length raw)
      observed <- readBoundedInput defaultMaxJstgBytes (plJstgOut positive)
      case observed of
        Left why -> ioError (userError (show why))
        Right input -> case parseJson (decodedText input) of
          Left why -> ioError (userError why)
          Right doc -> assert "fresh supplied worker identity, not cached Hello" (freshId doc)
  good <- BS.readFile publish
  (_,unbound0) <- prepare "unbound-helper" "Main.hs"
  let helper = "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang"
      unbound = unbound0 { plFrontend = (plFrontend unbound0) { srTool = helper, srToolArgs = ["--version"] } }
  refused <- run "unbound-helper" unbound
  assert "compiler helper is not the qualified frontend" (case refused of Left (ToolUnbound got _) -> got == helper; _ -> False)
  assert "unbound tool never produced output" . not =<< doesFileExist (plJstgOut unbound)
  preserved good
  (_,cached) <- prepare "cached-output" "Main.hs"
  BS.writeFile (plJstgOut cached) (BS.pack [99,97,99,104,101,100])
  refusedCached <- run "cached-output" cached
  assert "cached document refuses at freshness" (case refusedCached of Left (JstgNotFresh path _) -> path == plJstgOut cached; _ -> False)
  cachedBytes <- BS.readFile (plJstgOut cached)
  assert "cached bytes never replaced by a frontend run" (cachedBytes == BS.pack [99,97,99,104,101,100])
  preserved good
  (_,broken) <- prepare "failed-rebuild" "Broken.hs"
  refusedBroken <- run "failed-rebuild" broken
  assert "real invalid Haskell reaches frontend failure" (case refusedBroken of Left (FrontendFailed captured) -> coProc captured == ProcExit 1; _ -> False)
  preserved good
  (_,malformed0) <- prepare "malformed-document" "Main.hs"
  setEnv "PIPELINE_ACCEPT_C_SUPERVISOR" supervisor
  setEnv "PIPELINE_ACCEPT_FAULT_TARGET" (plJstgOut malformed0)
  setEnv "PIPELINE_ACCEPT_FAULT_EVIDENCE" (owned </> "fault-injection.json")
  let malformed = malformed0 { plFrontend = (plFrontend malformed0) { srSupervisor = fixtures </> "fault_supervisor.py" } }
  refusedMalformed <- run "malformed-document" malformed
  assert "fresh real-FE document fault-injected after C success refuses at earliest canonical barrier"
    (case refusedMalformed of Left (ValidationFailed "canonical" (Fail _)) -> True; _ -> False)
  malformedBytes <- BS.readFile (plJstgOut malformed)
  assert "exact controlled malformed bytes were consumed" (malformedBytes == BS.pack [123,34,102,111,114,109,97,116,34,58])
  preserved good
  (cancelDir,cancel0) <- prepare "cancel-frontend" "Main.hs"
  let record = cancelDir </> "filter-ready"
      cancel = cancel0 { plFrontend = (plFrontend cancel0) { srToolArgs = ["-F","-pgmF",fixtures </> "cancel_filter.py"] ++ srToolArgs (plFrontend cancel0) } }
  setEnv "PIPELINE_ACCEPT_CANCEL_RECORD" record
  cancelStart <- getMonotonicTime
  cancelDigestsBefore <- readIORef count
  done <- newEmptyMVar
  let start = forkIO $ do
        outcome <- try (runPipeline cancel) :: IO (Either SomeException (Either PipelineFailure PipelineSuccess))
        putMVar done outcome
      stop worker = do
        bounded "cancel worker cleanup" 15 (killThread worker)
        _ <- bounded "cancel worker joined" 5 (readMVar done)
        return ()
  bracket start stop $ \worker -> do
    waitFile record
    bounded "deliver real frontend cancellation" 15 (killThread worker)
    cancelled <- bounded "cancelled pipeline returns" 5 (readMVar done)
    writeFile (cancelDir </> "async-outcome.txt") (show cancelled ++ "\n")
    assert "pipeline propagates genuine ThreadKilled" (case cancelled of Left err -> fromException err == Just ThreadKilled; Right _ -> False)
  cancelEnd <- getMonotonicTime
  cancelDigestsAfter <- readIORef count
  assert "cancel reached real frontend after complete resource admission" (cancelDigestsAfter-cancelDigestsBefore == expectedDigests)
  putStrLn ("cancel-frontend seconds=" ++ show (cancelEnd-cancelStart) ++ " digestCalls=" ++ show (cancelDigestsAfter-cancelDigestsBefore))
  forM_ [record ++ ".filter-pid",record ++ ".frontend-pid"] $ \ledger -> do
    raw <- readFile ledger
    case readMaybe raw of
      Nothing -> ioError (userError ("malformed owned PID ledger " ++ ledger))
      Just pid -> do
        let loop = do absent <- gone pid; if absent then return () else threadDelay 20000 >> loop
        bounded ("owned cancelled PID absent " ++ show (pid :: ProcessID)) 5 loop
        putStrLn ("ABSENT cancelled pid=" ++ show pid)
  preserved good
  afterFds <- fds
  assert "no descriptors leak across real pipeline stages" (beforeFds == afterFds)
  writeFile (owned </> "fd-observations.txt") (show (beforeFds,afterFds) ++ "\n")
  names <- listDirectory owned
  assert "no atomic staging files survive" (all (not . starts "published.jstg.json.") names)
  putStrLn "PASS 6 live pipeline cases; only JSTG admission/publish, production obligations still pending"
  where
    starts prefix value = take (length prefix) value == prefix
