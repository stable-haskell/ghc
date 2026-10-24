-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Actual native SourceToJar acceptance. Build against the frozen parent
-- SourceToJar/Pipeline modules READ ONLY. This test neither assembles JARs
-- itself nor substitutes cached JSTG. A separate strict runtime check runs
-- ONLY the copied products and independent native-GHC oracle binaries.
-- Args: INSTALL_HOME C_SUPERVISOR PINNED_SHA256SUM FIXTURES FRESH_OWNED_DIR
-- [PRUNE_CLASSPATH]. The optional sixth argument binds the pruning
-- classpath for the pruned public-entry dispatch leg; without it that
-- leg records a loud SKIP (same precedent as the installed-resources
-- actual-install leg) and every other leg still runs.
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (DrainOutcome (..))
import Control.Exception (IOException, catch)
import Control.Monad (filterM, unless, when)
import qualified Data.ByteString as BS
import Data.Char (chr)
import Data.List (isSuffixOf)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTime)
import InstalledResources
import Jstg.Json (parseJson)
import Pipeline (PipelineFailure (..), defaultMaxJstgBytes)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import PruneStage (PruneTools (..))
import SourceToJar
  ( AutoTools (..)
  , JarFailure (..)
  , JarRequest (..)
  , JarSuccess (..)
  , noTiming
  , runSourceToJar
  , runSourceToJarAutoAnnouncedTimed
  , runSourceToJarPairAnnouncedTimed
  , runSourceToJarPrunedAnnouncedTimed
  )
import SupervisedCapture (CaptureCaps (..), CapturedOutcome (..), runCaptured)
import System.Directory (copyFile, createDirectory, doesDirectoryExist, doesFileExist, getFileSize, listDirectory)
import System.Environment (getArgs)
import System.FilePath ((</>), isAbsolute, splitSearchPath, takeDirectory, takeExtension, takeFileName)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Posix.IO (FdOption (CloseOnExec), queryFdOption)
import System.Posix.Types (Fd)
import System.Timeout (timeout)

assert :: String -> Bool -> IO ()
assert label ok = unless ok (ioError (userError label))

bounded :: String -> IO a -> IO a
bounded label action = do
  result <- timeout (300 * 1000000) action
  case result of
    Just value -> return value
    Nothing -> ioError (userError (label ++ ": exceeded 300-second case bound"))

fds :: IO [Fd]
fds = filterM open [0..511]
  where
    open fd = catch (queryFdOption fd CloseOnExec >> return True) absent
    absent :: IOException -> IO Bool
    absent _ = return False

-- Same established raw-byte provider as the qualified Pipeline acceptance:
-- pinned coreutils sha256sum through the actual frozen C/capture boundary.
-- A digest is never inferred from a manifest or supplied as a constant PASS.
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
    [home,supervisor,sha,fixtures,owned] -> check home supervisor sha fixtures owned Nothing
    [home,supervisor,sha,fixtures,owned,classpath] -> check home supervisor sha fixtures owned (Just classpath)
    _ -> ioError (userError "expected INSTALL_HOME C_SUPERVISOR SHA256SUM FIXTURES FRESH_OWNED_DIR [PRUNE_CLASSPATH]")

check :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> Maybe String -> IO ()
check home supervisor sha fixtures owned maybeClasspath = do
  createDirectory owned
  discovered <- discoverInstalledResources (Just home)
  resources <- case discovered of Left why -> ioError (userError (show why)); Right value -> return value
  let layout = discoveredLayout resources
      -- Independent frozen resource-set pin (never self-derived):
      -- 207 boot docs + 7 fixed (frontend, schema, compiler/rts/bcprov/
      -- validator jars, bootlib index) + 3 metadata (jdk, frontend-tools,
      -- native.json) + 3 tool-runtime (roots, seeds, producer seeds) + 2
      -- native-producer (envelope binary, digest-tool record) + 1 native
      -- asset = 223 total digest requests on the frozen install. The old
      -- pre-tool-runtime total (217) is replaced here, not derived via
      -- 'length', so a missing/extra request fails loudly.
      expectedDigests = 223
      -- Envelope use-site recheck (pre/post over the two native-producer
      -- snapshots, see 'attemptNativeEnvelope') adds four provider calls
      -- beyond Pipeline admission on every leg that reaches the envelope.
      -- Success legs therefore pin the live total plus that recheck.
      expectedEnvelopeExtra = 4
      expectedSuccessDigests = expectedDigests + expectedEnvelopeExtra
      boot = [bootPath doc | doc <- bootDocs resources]
      -- The native tool's execution depends on the envelope binary
      -- plus the installer-owned record naming its digest helper;
      -- both ride in digestRequests (snapshots, never authenticated
      -- here) on envelope-capable installs. The frozen-install pin
      -- requires their presence: without them no native claim can
      -- succeed and every build refuses at the envelope attempt.
      envelopeReq = DigestRequest "native module envelope" (nativeEnvelopePath layout) Nothing
      shaRecordReq = DigestRequest "digest tool path record snapshot" (installHome layout </> "libexec/ghc-jvm/sha256sum-path.txt") Nothing
  java <- case discoveredJava resources of
    AmbientJava path -> return path
    RecordedJava path -> return path
    SearchPathJava -> ioError (userError "actual install must bind its Java executable")
  -- Independent frozen pin: the exact resource set (207 boot docs, the
  -- two native-producer requests, obligations) plus the exact total
  -- (223). Never self-derived via 'length': a missing/extra request
  -- fails here, and the per-build gates below pin the live totals
  -- (admission plus the envelope use-site recheck) independently.
  assert "frozen 207-doc install with native-producer bindings and explicit production obligations"
    (length boot == 207 && envelopeReq `elem` digestRequests resources && shaRecordReq `elem` digestRequests resources && not (null (pendingChecks resources)) && length (digestRequests resources) == expectedDigests)
  writeFile (owned </> "initial-discovery-obligations.txt") (show (pendingChecks resources) ++ "\n")
  boundSchema <- digestWith supervisor sha (validatorSchema layout)
  assert "exact installed schema binding" (boundSchema == Right schemaSha256)
  input <- readBoundedInput 1048576 (validatorSchema layout)
  schema <- case input of
    Left why -> ioError (userError (show why))
    Right value -> case parseJson (decodedText value) of Left why -> ioError (userError why); Right doc -> return doc
  count <- newIORef (0 :: Int)
  let provider path = do
        modifyIORef' count (+1)
        value <- digestWith supervisor sha path
        appendFile (owned </> "digest-observations.txt") (show (path,value) ++ "\n")
        return value
      sourceDir = owned </> "source with spaces"
      outputDir = owned </> "output with spaces"
      source = sourceDir </> "Main.hs"
      output = outputDir </> "Greeting app.jar"
      unowned = output ++ ".stage"
      sentinel = unowned </> "user-owned.bin"
      sentinelBytes = BS.pack [0,117,115,101,114,255,10]
      req out = JarRequest
        { jrHome = Just home, jrDigestProvider = Just provider
        , jrSchema = schema, jrMaxJstgBytes = defaultMaxJstgBytes
        , jrSupervisor = supervisor, jrTimeoutSecs = 120, jrCpuSecs = 60
        , jrCaps = CaptureCaps 1048576 4194304 1048576 4194304
        , jrSource = source, jrOutput = out, jrOpt = "-O1", jrPrune = False, jrFrontendChecks = [], jrSaveMainJstg = Nothing }
      -- Success legs reach the envelope and therefore pin the live
      -- total plus its pre/post snapshot recheck (independent exact).
      -- Failure legs refuse at the frontend before any envelope use, so
      -- they pin exactly the admission total. Both gates are independent
      -- exact counts, never self-derived lengths.
      run name request = do
        before <- readIORef count
        start <- getMonotonicTime
        outcome <- bounded name (runSourceToJar request)
        end <- getMonotonicTime
        after <- readIORef count
        writeFile (owned </> (name ++ ".outcome.txt")) (show outcome ++ "\n")
        putStrLn (name ++ " seconds=" ++ show (end-start) ++ " digestCalls=" ++ show (after-before) ++ " outcome=" ++ show outcome)
        assert (name ++ ": reached admitted JSTG stage plus envelope recheck") (after-before == expectedSuccessDigests)
        return outcome
      runFailure name request = do
        before <- readIORef count
        start <- getMonotonicTime
        outcome <- bounded name (runSourceToJar request)
        end <- getMonotonicTime
        after <- readIORef count
        writeFile (owned </> (name ++ ".outcome.txt")) (show outcome ++ "\n")
        putStrLn (name ++ " seconds=" ++ show (end-start) ++ " digestCalls=" ++ show (after-before) ++ " outcome=" ++ show outcome)
        assert (name ++ ": frontend refusal pins exactly the admission total") (after-before == expectedDigests)
        return outcome
      -- Polymorphic counted run for the additive public-entry legs:
      -- same observations as 'run', but the digest gate is a lower
      -- bound (the auto/pair/pruned stages hash source stability,
      -- entry bindings and staged artifacts beyond the Pipeline
      -- admission count, plus the envelope pre/post recheck) and the
      -- caller pins the entry's own announcements plus the full
      -- receipt discipline including the required native claim.
      runCounted name action request = do
        before <- readIORef count
        start <- getMonotonicTime
        outcome <- bounded name (action request)
        end <- getMonotonicTime
        after <- readIORef count
        writeFile (owned </> (name ++ ".outcome.txt")) (show outcome ++ "\n")
        putStrLn (name ++ " seconds=" ++ show (end-start) ++ " digestCalls=" ++ show (after-before) ++ " outcome=" ++ show outcome)
        assert (name ++ ": admission fully hashed at least once per request") (after-before >= expectedDigests)
        return outcome
      clean out = do
        names <- listDirectory outputDir
        let prefix = takeFileName out ++ "."
            survivors = filter (starts prefix) names
            unownedOut = out ++ ".stage"
        hasUnowned <- doesDirectoryExist unownedOut
        let permitted = if hasUnowned then [takeFileName unownedOut] else []
        assert ("no owned staging/atomic partials: " ++ out) (survivors == permitted)
        when hasUnowned $ do
          actual <- BS.readFile (unownedOut </> "user-owned.bin")
          assert "unowned existing <out>.stage bytes preserved" (actual == sentinelBytes)
          entries <- listDirectory unownedOut
          assert "unowned existing <out>.stage entries preserved" (entries == ["user-owned.bin"])
      successOn name out result = case result of
        Left why -> ioError (userError (name ++ ": " ++ show why))
        Right receipt -> do
          size <- getFileSize out
          assert "receipt binds actual final JAR bytes" (jsOutput receipt == out && jsBytes receipt == size && size > 0 && jsJstgBytes receipt > 0)
          checkReceipt java layout boot out receipt
          clean out
      -- Native-claim gate for the additive public-entry dispatch legs
      -- (auto/pair/pruned): a legacy fallback (Nothing envelope) must
      -- never PASS here. The greeting admits no worker, so the auto and
      -- pair entries finish the ordinary product via the native claim;
      -- the pruned entry runs the native-first flow. All three ride the
      -- actual public entry points and must carry the actual native-claim
      -- logical plus wrapper receipts.
      successNativeOn name out result = case result of
        Left why -> ioError (userError (name ++ ": " ++ show why))
        Right receipt -> do
          assert (name ++ ": native claim required (no legacy fallback)") (jsEnvelopeArgv receipt /= Nothing)
          assert (name ++ ": native boot evidence required") (jsBootArgv receipt /= Nothing)
          assert (name ++ ": native envelope staged evidence required") (jsEnvelopeStageArgv receipt /= Nothing)
          assert (name ++ ": native boot staged evidence required") (jsBootStageArgv receipt /= Nothing)
          successOn name out (Right receipt)
      success name result = successOn name output result
  createDirectory sourceDir
  createDirectory outputDir
  createDirectory unowned
  BS.writeFile sentinel sentinelBytes
  beforeFds <- fds
  copyFile (fixtures </> "Hello.hs") source
  assert "fresh output absent before real source build" . not =<< doesFileExist output
  hello <- run "fresh-hello-spaces-unowned-stage" (req output)
  success "fresh hello" hello
  copyFile output (owned </> "hello.jar")
  helloBytes <- BS.readFile output
  copyFile (fixtures </> "Changed.hs") source
  changed <- run "changed-greeting-rebuild" (req output)
  success "changed greeting" changed
  changedBytes <- BS.readFile output
  assert "changed source produces different product bytes" (changedBytes /= helloBytes)
  copyFile output (owned </> "changed.jar")
  copyFile (fixtures </> "Broken.hs") source
  let failedOut = outputDir </> "bad fresh.jar"
      isFrontendFailure result = case result of
        Left (JarJSTG (FrontendFailed capture)) -> coProc capture == ProcExit 1
        _ -> False
  failed <- runFailure "failed-fresh" (req failedOut)
  assert "fresh invalid Haskell reaches real frontend failure" (isFrontendFailure failed)
  assert "failed fresh build creates no final JAR" . not =<< doesFileExist failedOut
  clean failedOut
  rebuilt <- runFailure "failed-rebuild" (req output)
  assert "invalid rebuild reaches real frontend failure" (isFrontendFailure rebuilt)
  preserved <- BS.readFile output
  assert "failed rebuild preserves previous JAR byte-for-byte" (preserved == changedBytes)
  copyFile output (owned </> "preserved-after-failure.jar")
  clean output
  -- Public Auto/Pair/pruned dispatch through the actual entry points,
  -- never command builders. The greeting admits no worker, so the
  -- auto and pair entries finish the ordinary product; the pruned
  -- entry runs the native-first flow (envelope attempt, then the
  -- existing pruning stages) on the same bytes. Each leg pins its
  -- own exact two announcements, the full receipt discipline
  -- (including the observed wrapped/staged argv), and owned-stage
  -- removal with its own unowned sentinel preserved.
  copyFile (fixtures </> "Hello.hs") source
  let autoOut = outputDir </> "Auto app.jar"
      pairOut = outputDir </> "Pair app.jar"
      pruneOut = outputDir </> "Pruned app.jar"
      plant out = do
        createDirectory (out ++ ".stage")
        BS.writeFile (out ++ ".stage/user-owned.bin") sentinelBytes
      -- All additive dispatch legs ride the actual public entry points
      -- and MUST carry the actual native-claim logical plus wrapper
      -- receipts. A legacy fallback (Nothing envelope) fails here loudly;
      -- SKIP stays SKIP and never becomes PASS (see the classpath case).
      dispatch name out phases action request = do
        seen <- newIORef ([] :: [String])
        let ann line = modifyIORef' seen (line :) >> putStrLn line
        outcome <- runCounted name (action ann) request
        linesSeen <- reverse <$> readIORef seen
        phases linesSeen
        successNativeOn name out (fmap fst outcome)
        copyFile out (owned </> (name ++ ".jar"))
  plant autoOut
  plant pairOut
  autoPhases <- newIORef ([] :: [String])
  dispatch "auto-dispatch" autoOut (writeIORef autoPhases)
    (\ann -> runSourceToJarAutoAnnouncedTimed noTiming ann AutoTools) (req autoOut)
  autoLines <- readIORef autoPhases
  assert "auto entry announces exactly Compiling/Linking" (autoLines == ["Compiling Main.hs", "Linking Auto app.jar"])
  pairPhases <- newIORef ([] :: [String])
  dispatch "pair-dispatch" pairOut (writeIORef pairPhases)
    (\ann -> runSourceToJarPairAnnouncedTimed noTiming ann AutoTools) (req pairOut)
  pairLines <- readIORef pairPhases
  assert "pair entry announces exactly Compiling/Linking" (pairLines == ["Compiling Main.hs", "Linking Pair app.jar"])
  prunedSkipped <- case maybeClasspath of
    Nothing -> do
      writeFile (owned </> "pruned-dispatch.txt")
        "SKIP: no PRUNE_CLASSPATH bound; pruned public-entry dispatch not exercised\n"
      pure True
    Just classpath -> do
      let entries = splitSearchPath classpath
      assert "caller prune classpath entries must be absolute" (not (null entries) && all isAbsolute entries)
      plant pruneOut
      prunePhases <- newIORef ([] :: [String])
      dispatch "pruned-dispatch" pruneOut (writeIORef prunePhases)
        (\ann -> runSourceToJarPrunedAnnouncedTimed noTiming ann (PruneTools java entries) 135)
        ((req pruneOut) {jrPrune = True})
      pruneLines <- readIORef prunePhases
      assert "pruned entry announces exactly Compiling/Linking" (pruneLines == ["Compiling Main.hs", "Linking Pruned app.jar"])
      pure False
  afterFds <- fds
  assert "no descriptors leak across four real source-to-JAR stages" (beforeFds == afterFds)
  writeFile (owned </> "fd-observations.txt") (show (beforeFds,afterFds) ++ "\n")
  finalFds <- fds
  assert "no descriptors leak across public-entry dispatch legs" (beforeFds == finalFds)
  writeFile (owned </> "fd-dispatch-observations.txt") (show (beforeFds,finalFds) ++ "\n")
  if prunedSkipped
    then putStrLn "SKIP pruned public-entry dispatch not exercised (no PRUNE_CLASSPATH); legacy/auto/pair legs passed with required native claims, copied-JAR runtime/native-oracle acceptance still REQUIRED"
    else putStrLn "PASS native SourceToJar legacy/auto/pair/pruned public-entry dispatches; copied-JAR runtime/native-oracle acceptance still REQUIRED"
  where
    starts prefix value = take (length prefix) value == prefix

-- Independently spell the frozen reference argv, rather than using the
-- implementation's command builders to assert their own result. Both Java
-- stages must contain the executable exactly once, followed by actual args.
-- The program JAR is located by its --jar operand, never by position: the
-- native envelope-java argv carries a trailing --envelope operand that a
-- fixed drop would misread as the program. The ordinary auto route builds
-- its claim receipts with the same builders, so these pins cover the auto
-- path's identical shapes as well.
checkReceipt :: FilePath -> InstalledLayout -> [FilePath] -> FilePath -> JarSuccess -> IO ()
checkReceipt java layout boot output receipt = do
  let cc = jsCompileArgv receipt
      ac = jsAssembleArgv receipt
      cp = compilerJar layout ++ ":" ++ rtsJar layout ++ ":" ++ bcprovJar layout
      -- A staged run's observed argv wraps its logical argv: the
      -- clean-environment prefix and the sandbox wrapper precede the
      -- tool invocation unchanged at the tail. Mirrors the prune
      -- acceptance's wrapped-argv pin.
      wrappedAs logical actual = take 2 actual == ["/usr/bin/env", "-i"]
        && "/usr/bin/sandbox-exec" `elem` actual && logical `isSuffixOf` actual
  program <- case dropWhile (/= "--jar") cc of
    (_ : path : _) -> return path
    _ -> ioError (userError "compiler receipt missing --jar operand")
  let stage = takeDirectory program
      fresh = stage </> "jstg/Main.jstg.json"
      expectedAC = [java,"--enable-native-access=ALL-UNNAMED","-Xmx1g","-XX:ActiveProcessorCount=4","-cp",cp,"ghcjvm.compiler.AssembleExecutable","--program",program,"--rts",rtsClasses layout,"--dep",bcprovJar layout,"--native",nativeDir layout,"--licenses",licensesDir layout,"--out",stage </> "out.jar"]
  assert "compile stage argv wraps the observed logical compile argv"
    (maybe False (wrappedAs cc) (jsCompileStageArgv receipt))
  assert "assembly stage argv wraps the observed logical assembly argv"
    (maybe False (wrappedAs ac) (jsAssembleStageArgv receipt))
  case jsEnvelopeArgv receipt of
    Nothing -> do
      assert "legacy path carries no boot-only compile evidence" (jsBootArgv receipt == Nothing)
      assert "legacy path carries no staged envelope evidence" (jsEnvelopeStageArgv receipt == Nothing)
      assert "legacy path carries no staged boot evidence" (jsBootStageArgv receipt == Nothing)
      let expectedCC = [java,"-Xmx1g","-XX:ActiveProcessorCount=4","-cp",cp,"ghcjvm.compiler.Main","--require-entry","--jar",program] ++ boot ++ [fresh]
      assert "exact compiler argv includes bootDocs in index order, no duplicated Java" (cc == expectedCC)
    Just envArgv -> do
      -- Native route: the fresh module never reaches Java lowering. The
      -- compile argv is the mechanical envelope application; the boot
      -- docs compile separately without --require-entry (that argv is
      -- deterministic from the install layout and boot index, spelled
      -- independently here, while the envelope argv below is the
      -- carried receipt -- and both now carry their observed
      -- wrapped/staged counterparts, pinned below). The fresh source
      -- path itself travels in the envelope argv; only its position,
      -- flag and .hs spelling are pinned here, since this check is
      -- not given the source path. The digest tool travels pinned
      -- too: it must equal the installed sha256sum record content,
      -- never a PATH guess.
      let env = stage </> "envelope.json"
          expectedEC = [java,"-Xmx1g","-XX:ActiveProcessorCount=4","-cp",cp,"ghcjvm.compiler.finished.ModuleEnvelopeMain","--jar",program,"--envelope",env]
          expectedBoot = [java,"-Xmx1g","-XX:ActiveProcessorCount=4","-cp",cp,"ghcjvm.compiler.Main","--jar",program] ++ boot
          tool = nativeEnvelopePath layout
      assert "native envelope-java argv is exact, no Java lowering of fresh module" (cc == expectedEC)
      assert "boot-only compile evidence pins boot docs without entry gate or fresh module" (jsBootArgv receipt == Just expectedBoot)
      assert "envelope producer staged argv wraps the observed logical producer argv"
        (maybe False (wrappedAs envArgv) (jsEnvelopeStageArgv receipt))
      assert "boot compile staged argv wraps the observed logical boot argv"
        (maybe False (wrappedAs expectedBoot) (jsBootStageArgv receipt))
      shaRecord <- readFile (installHome layout </> "libexec/ghc-jvm/sha256sum-path.txt")
      case (envArgv, lines shaRecord) of
        ([t, "--doc", doc, "--source", src, "--out", out, "--sha256sum", sha], [pinned])
          | t == tool && doc == fresh && out == env && takeExtension src == ".hs" && sha == pinned -> pure ()
        _ -> ioError (userError "native envelope Haskell argv shape disagrees")
  assert "exact assembler argv, no duplicated Java" (ac == expectedAC)
  assert "owned stage is adjacent to final output" (takeDirectory stage == takeDirectory output && stage /= output ++ ".stage")
  assert "owned exclusive stage removed after success" . not =<< doesDirectoryExist stage
