-- SPDX-License-Identifier: Apache-2.0
-- | Spawn-free wiring checks for the additive resource verifier. Run with
-- REAL_READONLY_INSTALL_HOME EXISTING_OWNED_DIR. Discovery reads the real
-- installation; no digest tool, frontend, JVM, validation or publication runs.
-- Fixture snapshots below exercise admission wiring, not authenticated hashes.
-- Strict build and execution are UNRUN until an admitted resource window.
-- Build with the native-jar-check-build package/include closure, substituting
-- this Main and separate owned object/dump/output directories.
module Main (main) where

import Control.Exception (AsyncException (ThreadKilled), throwIO, try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import InstalledResources
  ( DigestRequest (..), DigestSnapshot (..), DiscoveredResources (..)
  , RefusalCode (..), ResourceRefusal (..), discoverInstalledResources )
import Jstg.Json (JVal (..))
import Pipeline
  ( PipelineFailure (..), PipelineRequest (..), PipelineSuccess
  , ResourceVerifier, defaultMaxJstgBytes, runPipelineTimed
  , runPipelineTimedWithVerifier )
import PipelineTiming
  ( Phase (ResourceDigests), TimingEvent (..), TimingExit (..)
  , noTiming, timingWithClock )
import ProcAdapter (SupervisedRequest (..))
import PruneStage (PruneTools (..))
import qualified SourceToJar as Jar
import SupervisedCapture (CaptureCaps (..))
import System.Directory (doesPathExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), isAbsolute)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

type Outcome = Either PipelineFailure PipelineSuccess

request :: FilePath -> FilePath -> PipelineRequest
request home owned = PipelineRequest
  { plHome = Just home
  , plDigestProvider = Just (\_ -> ioError (userError "legacy provider evaluated"))
  , plFrontend = SupervisedRequest "/unused/supervisor" "unbound-relative-tool" [] 5 5 10
  , plCaps = CaptureCaps 1024 4096 1024 4096
  , plJstgOut = owned </> "unused.jstg.json"
  , plMaxJstgBytes = defaultMaxJstgBytes
  , plSchema = JStr "unused-schema"
  , plPublish = owned </> "unused-published.jstg.json"
  , plStagePolicy = Nothing
  }

refusal :: ResourceRefusal
refusal = ResourceRefusal DigestUnavailable "verifier-control" "exact refusal"

-- No bytes are hashed here. Expected values satisfy the existing admission
-- check; snapshot-only zero values remain observed, never authenticated.
fixtureSnapshots :: DiscoveredResources -> [DigestSnapshot]
fixtureSnapshots resources = map fixture (digestRequests resources)
  where
    fixture req = DigestSnapshot req (maybe (replicate 64 '0') id (expectedSha256 req))

isDiscovery, isAdmission, isUnbound :: Outcome -> Bool
isDiscovery (Left (DiscoveryFailed _)) = True
isDiscovery _ = False
isAdmission (Left (AdmissionFailed _)) = True
isAdmission _ = False
isUnbound (Left (ToolUnbound "unbound-relative-tool" _)) = True
isUnbound _ = False

check :: String -> Bool -> IO Bool
check name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [home, owned] | isAbsolute home && isAbsolute owned -> runChecks home owned
    _ -> putStrLn "usage: pipeline-verifier-check REAL_READONLY_INSTALL_HOME EXISTING_OWNED_DIR" >> exitFailure

runChecks :: FilePath -> FilePath -> IO ()
runChecks home owned = do
  before <- sort <$> listDirectory owned
  let missing = owned </> "absent-installed-home"
      req = request home owned
      badReq = req {plHome = Just missing}
  occupied <- doesPathExist missing
  if occupied then putStrLn "absent-installed-home must not exist" >> exitFailure else return ()
  discovered <- discoverInstalledResources (Just home)
  resources <- case discovered of
    Left why -> putStrLn ("real installation discovery refused: " ++ show why) >> exitFailure
    Right value -> return value
  populated <- check "real discovery has digest requests" (not (null (digestRequests resources)))
  calls <- newIORef []
  let remember value = modifyIORef' calls (++ [value]) >> return (Left refusal)
  absent <- runPipelineTimedWithVerifier noTiming remember badReq
  unseen <- readIORef calls
  a <- check "discovery refuses before verifier" (isDiscovery absent && null unseen)
  refused <- runPipelineTimedWithVerifier noTiming remember req
  seen <- readIORef calls
  b <- check "one fresh discovery reaches only the selected verifier"
    (refused == Left (IntegrityFailed refusal) && seen == [resources])
  again <- runPipelineTimedWithVerifier noTiming remember badReq
  stillSeen <- readIORef calls
  c <- check "later missing home cannot reuse prior discovery"
    (isDiscovery again && stillSeen == [resources])

  missingSnaps <- runPipelineTimedWithVerifier noTiming (\_ -> return (Right [])) req
  d <- check "missing snapshots still refuse at admission" (isAdmission missingSnaps)
  duplicate <- runPipelineTimedWithVerifier noTiming (\fresh ->
    let snaps = fixtureSnapshots fresh in return (Right (snaps ++ take 1 snaps))) req
  e <- check "duplicate snapshots still refuse at admission" (isAdmission duplicate)
  mismatch <- runPipelineTimedWithVerifier noTiming (\fresh ->
    return (Right (map (\snap -> snap {snapshotSha256 = "invalid"}) (fixtureSnapshots fresh)))) req
  f <- check "expected digest is rechecked at admission" (isAdmission mismatch)
  admitted <- runPipelineTimedWithVerifier noTiming (return . Right . fixtureSnapshots) req
  g <- check "admission success retains original frontend binding refusal" (isUnbound admitted)
  legacyCalls <- newIORef (0 :: Int)
  let legacyReq = req {plDigestProvider = Just (\_ -> do
        modifyIORef' legacyCalls (+ 1)
        return (Left "legacy refusal"))}
  legacy <- runPipelineTimed noTiming legacyReq
  n <- readIORef legacyCalls
  h <- check "legacy entry retains its per-file provider" (n == 1 && case legacy of
    Left (IntegrityFailed why) -> refusalCode why == DigestUnavailable
    _ -> False)

  events <- newIORef []
  let timing = timingWithClock (return 0) (\event -> modifyIORef' events (++ [event]))
      timedVerifier fresh = do
        begun <- readIORef events
        if begun == [TimingBegin ResourceDigests 0] && fresh == resources
          then return (Left refusal)
          else ioError (userError "verifier outside its digest interval")
  timed <- runPipelineTimedWithVerifier timing timedVerifier req
  returnedEvents <- readIORef events
  i <- check "one outer digest interval surrounds callback refusal"
    (timed == Left (IntegrityFailed refusal) && returnedEvents ==
      [TimingBegin ResourceDigests 0, TimingEnd ResourceDigests 0 0 Returned])
  raisedEvents <- newIORef []
  let raisedTiming = timingWithClock (return 0) (\event -> modifyIORef' raisedEvents (++ [event]))
      broken :: ResourceVerifier
      broken _ = ioError (userError "verifier-sync-control")
  brokenResult <- runPipelineTimedWithVerifier raisedTiming broken req
  raised <- readIORef raisedEvents
  j <- check "sync callback failure retains pipeline failure and raised timing"
    ((case brokenResult of
        Left (PublishFailed path why) -> path == plPublish req && "verifier-sync-control" `isInfixOf` why
        _ -> False) && raised ==
      [TimingBegin ResourceDigests 0, TimingEnd ResourceDigests 0 0 Raised])
  cancelled <- try (runPipelineTimedWithVerifier noTiming (\_ -> throwIO ThreadKilled) req)
    :: IO (Either AsyncException Outcome)
  k <- check "callback async cancellation propagates" (cancelled == Left ThreadKilled)

  wrapperResults <- wrapperChecks owned
  after <- sort <$> listDirectory owned
  l <- check "refusal checks create no staging or publication" (before == after)
  let results = [populated, a, b, c, d, e, f, g, h, i, j, k, l] ++ wrapperResults
  putStrLn (show (length (filter id results)) ++ "/" ++ show (length results) ++ " checks passed")
  if and results then return () else exitFailure

-- Invalid optimization refuses before tools, discovery or stage allocation.
-- Comparing old and new wrappers also protects the original refusal detail.
wrapperChecks :: FilePath -> IO [Bool]
wrapperChecks owned = do
  calls <- newIORef (0 :: Int)
  let verifier _ = modifyIORef' calls (+ 1) >> return (Left refusal)
      ann _ = ioError (userError "announcement before usage refusal")
      tools = PruneTools "/unused/java" ["/unused/compiler.jar"]
      req = Jar.JarRequest
        { Jar.jrHome = Nothing
        , Jar.jrDigestProvider = Nothing
        , Jar.jrSchema = JStr "unused-schema"
        , Jar.jrMaxJstgBytes = 1024
        , Jar.jrSupervisor = "/unused/supervisor"
        , Jar.jrTimeoutSecs = 5
        , Jar.jrCpuSecs = 5
        , Jar.jrCaps = CaptureCaps 1024 4096 1024 4096
        , Jar.jrSource = owned </> "Main.hs"
        , Jar.jrSourceDisplay = owned </> "Main.hs"
        , Jar.jrDriverCwd = owned
        , Jar.jrOutput = owned </> "Main.jar"
        , Jar.jrOpt = "invalid-opt"
        , Jar.jrPrune = False
        , Jar.jrFrontendChecks = []
        , Jar.jrSaveMainJstg = Nothing
        , Jar.jrCompileOnly = False
        , Jar.jrExtraSources = []
        , Jar.jrFrontendArgs = []
        , Jar.jrOutputDir = Nothing
        , Jar.jrHidir = Nothing
        , Jar.jrOdir = Nothing
        , Jar.jrHiedir = Nothing
        , Jar.jrOutputExplicit = False
        }
  autoOld <- Jar.runSourceToJarAutoAnnouncedTimed noTiming ann Jar.AutoTools req
  autoNew <- Jar.runSourceToJarAutoAnnouncedTimedWithVerifier Nothing noTiming verifier ann Jar.AutoTools req
  auto <- check "auto strategy preserves usage refusal before callback"
    (autoNew == autoOld && case autoNew of Left (Jar.JarUsage _) -> True; _ -> False)
  pruneOld <- Jar.runSourceToJarPrunedAnnouncedTimed noTiming ann tools 10 req
  pruneNew <- Jar.runSourceToJarPrunedAnnouncedTimedWithVerifier Nothing noTiming verifier ann tools 10 req
  prune <- check "pruned strategy preserves usage refusal before callback"
    (pruneNew == pruneOld && case pruneNew of Left (Jar.JarUsage _) -> True; _ -> False)
  pairOld <- Jar.runSourceToJarPairAnnouncedTimed noTiming ann Jar.AutoTools req
  pairNew <- Jar.runSourceToJarPairAnnouncedTimedWithVerifier Nothing noTiming verifier ann Jar.AutoTools req
  pair <- check "pair strategy preserves usage refusal before callback"
    (pairNew == pairOld && case pairNew of Left (Jar.JarUsage _) -> True; _ -> False)
  let pruneReq = req {Jar.jrPrune = True}
  pairPruneOld <- Jar.runSourceToJarPairAnnouncedTimed noTiming ann Jar.AutoTools pruneReq
  pairPruneNew <- Jar.runSourceToJarPairAnnouncedTimedWithVerifier Nothing noTiming verifier ann Jar.AutoTools pruneReq
  pairPrune <- check "pair strategy preserves prune incompatibility before callback"
    (pairPruneNew == pairPruneOld && case pairPruneNew of Left (Jar.JarUsage _) -> True; _ -> False)
  count <- readIORef calls
  idle <- check "no early source wrapper invokes verifier" (count == 0)
  return [auto, prune, pair, pairPrune, idle]
