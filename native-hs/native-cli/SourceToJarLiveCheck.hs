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

import BootArchiveReuse (BootArchiveReuse (..))
import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (DrainOutcome (..))
import Control.Exception (IOException, catch, evaluate)
import Control.Monad (filterM, unless, when)
import qualified Data.ByteString as BS
import Data.Char (chr)
import Data.List (isInfixOf, isSuffixOf, stripPrefix, uncons)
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
      -- Independent frozen resource-set pin (never self-derived via
      -- 'length' on discovery output): 207 boot docs (prepare-demo-stage
      -- recipe: base 204 + 3 verified O1 extras) + 7 fixed (frontend,
      -- schema, compiler/rts/bcprov/validator jars, bootlib index) + 3
      -- metadata (jdk, frontend-tools, native.json) + 3 tool-runtime
      -- (roots, seeds, frontend producer seeds) + 1 envelope binary +
      -- 1 envelope producer seeds snapshot + 1 digest-tool record +
      -- 1 native asset (the native.json recipe emits exactly one asset
      -- object) = 224 total digest requests on the frozen install. The
      -- old pre-envelope-record total (223) counted the envelope binary
      -- beside the digest-tool record but predates the
      -- envelope-producer-seeds snapshot request; a missing/extra
      -- request fails loudly here.
      expectedDigests = 224
      -- Envelope use-site recheck (pre/post over the two envelope
      -- snapshot requests, the binary plus the digest-tool record
      -- ONLY, see 'attemptNativeEnvelope') adds four provider calls
      -- beyond Pipeline admission on every leg that reaches the envelope.
      -- The recheck hashes the same snapshot paths pre/post, so the
      -- Just binding below changes WHAT is compared, never the call
      -- count. Success legs therefore pin the live total plus that
      -- recheck.
      expectedEnvelopeExtra = 4
      expectedSuccessDigests = expectedDigests + expectedEnvelopeExtra
      boot = [bootPath doc | doc <- bootDocs resources]
      -- The envelope producer record is installer-emitted provenance
      -- binding the installed envelope binary (SHA-256) to its finite
      -- producer roots. The record SHA is read here DIRECTLY from the
      -- frozen record bytes with a strict first-line grammar of its
      -- own -- never from discovery output -- and becomes the expected
      -- digest of the envelope binary request below. Digest
      -- verification then authenticates the installed binary against
      -- the record (a stale record refuses with DigestMismatch at
      -- admission); the record itself stays an admission-time
      -- snapshot only -- 'envelopeSnapshotRequests' covers the
      -- envelope binary plus the digest-tool path record at use,
      -- never this seeds record, which is not re-hashed pre/post.
      envelopeRecordPath = installHome layout </> "libexec/ghc-jvm/envelope-producer-seeds.txt"
  java <- case discoveredJava resources of
    AmbientJava path -> return path
    RecordedJava path -> return path
    SearchPathJava -> ioError (userError "actual install must bind its Java executable")
  -- Independent read of the frozen envelope producer record: strict
  -- first-line grammar over the raw bytes ('envelope <64 lowercase
  -- hex>'), parsed here without discovery. A missing or malformed
  -- record fails here before any digest work, exactly as discovery
  -- refuses a missing record (requireFile) or a malformed one
  -- (parseEnvelopeProducerSeeds).
  envelopeRecordText <- readFile envelopeRecordPath
  envelopeRecordSha <- case lines envelopeRecordText of
    (first : _) | Just hex <- stripPrefix "envelope " first
                , length hex == 64
                , all (`elem` "0123456789abcdef") hex -> pure hex
    _ -> ioError (userError "frozen envelope producer record first line must be 'envelope <64 lowercase hex>'")
  let requests = digestRequests resources
      countLabel label = length (filter ((== label) . digestLabel) requests)
      -- The native tool's execution depends on the envelope binary
      -- (SHA-bound to the frozen record, never snapshotted as
      -- Nothing) plus the installer-owned records naming the digest
      -- helper and the envelope producer seeds. The frozen-install
      -- pin requires their presence with exactly these semantics:
      -- without them no native claim can succeed and every build
      -- refuses at the envelope attempt.
      envelopeReq = DigestRequest "native module envelope" (nativeEnvelopePath layout) (Just envelopeRecordSha)
      shaRecordReq = DigestRequest "digest tool path record snapshot" (installHome layout </> "libexec/ghc-jvm/sha256sum-path.txt") Nothing
      envelopeSeedsReq = DigestRequest "envelope producer seeds snapshot" envelopeRecordPath Nothing
  -- Independent frozen pin: the exact expected set (207 boot docs, the
  -- SHA-bound envelope request, the producer/seed records, obligations)
  -- plus the exact total (224). Category counts come from the fixed
  -- request labels, never from self-derived 'length' aliases: a
  -- missing/extra request fails here, and the per-build gates below
  -- pin the live totals (admission plus the envelope use-site recheck)
  -- independently.
  assert "frozen 207-doc install with SHA-bound envelope and explicit production obligations"
    (length boot == 207 && countLabel "bootlib doc" == 207
    && countLabel "frontend" == 1 && countLabel "validator schema" == 1
    && countLabel "compiler.jar snapshot" == 1 && countLabel "rts.jar snapshot" == 1
    && countLabel "bcprov.jar snapshot" == 1 && countLabel "validator.jar snapshot" == 1
    && countLabel "bootlib index snapshot" == 1
    && countLabel "metadata snapshot" == 3
    && countLabel "tool runtime roots snapshot" == 1
    && countLabel "tool runtime seeds snapshot" == 1
    && countLabel "frontend producer seeds snapshot" == 1
    && countLabel "native module envelope" == 1
    && countLabel "envelope producer seeds snapshot" == 1
    && countLabel "digest tool path record snapshot" == 1
    && countLabel "native asset (not loaded)" == 1
    && envelopeReq `elem` requests && shaRecordReq `elem` requests && envelopeSeedsReq `elem` requests
    && envelopeSnapshotRequests resources == [envelopeReq, shaRecordReq]
    && not (null (pendingChecks resources)) && length requests == expectedDigests)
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
        , jrSource = source, jrSourceDisplay = source, jrDriverCwd = takeDirectory source, jrOutput = out, jrOpt = "-O1", jrPrune = False, jrFrontendChecks = [], jrSaveMainJstg = Nothing, jrCompileOnly = False, jrExtraSources = [], jrFrontendArgs = [], jrOutputDir = Nothing, jrHidir = Nothing, jrOdir = Nothing, jrHiedir = Nothing, jrOutputExplicit = False }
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
          assert (name ++ ": native envelope staged evidence required") (jsEnvelopeStageArgv receipt /= Nothing)
          case jsBootReuse receipt of
            Just (BootCompiled _ _ _) -> do
              assert (name ++ ": native boot evidence required") (jsBootArgv receipt /= Nothing)
              assert (name ++ ": native boot staged evidence required") (jsBootStageArgv receipt /= Nothing)
            Just (ArchiveReused _ _ _ _ _ _) ->
              assert (name ++ ": reuse leg carries no boot compile argv")
                (jsBootArgv receipt == Nothing && jsBootStageArgv receipt == Nothing)
            _ -> ioError (userError (name ++ ": native claim must carry a boot-library receipt"))
          successOn name out (Right receipt :: Either JarFailure JarSuccess)
      success name result = successOn name output result
      -- Producer-record negative cases (fixtures minted under owned,
      -- never in the install): the missing/stale/noncovering-record
      -- refusals plus the emitter-grammar refusal contract. Discovery
      -- of a missing record cannot be exercised here without mutating
      -- the frozen install; that path is the shared requireFile
      -- mechanism (same family as missing-required-file refusals in
      -- the resource checks), so the harness pins the grammar side
      -- (empty input refuses) plus record presence on this capable
      -- install. The stale case hashes the REAL installed binary
      -- through the established supervisor/sha256sum provider, so a
      -- well-formed record bound to different bytes refuses with
      -- DigestMismatch at verification. The emitter contract mirrors
      -- 'check_record_bytes' in
      -- scripts/emit_envelope_producer_seeds.py, one refusal per
      -- malformed shape; the SHA-mismatch emitter refusal (emitted
      -- --envelope-sha differs from the file bytes) corresponds to
      -- the stale verification refusal below.
      negativeProducerCases = do
        let negDir = owned </> "negative-producer"
            shaA = replicate 64 'a'
            root :: Int -> String
            root i = "/nix/store/" ++ replicate 32 'a' ++ "-negative" ++ show i
            goodRoot = root 0
            -- Total: the caller only ever passes the validated 64-hex
            -- record SHA, but an empty bound must fail closed at the
            -- grammar check below, never crash on partial head/tail
            -- (See Note [Total terminal-op checks] in
            -- ModuleStmEntrySeqHandlerCheck for the same discipline).
            badSha [] = []
            badSha (c : rest) = (if c == 'a' then 'b' else 'a') : rest
            expectRefusal label seedsInput = case parseEnvelopeProducerSeeds "negative-fixture" seedsInput of
              Left refusal | refusalCode refusal == MalformedResource && refusalExitCode refusal == 2 ->
                putStrLn ("PASS " ++ label)
              _ -> ioError (userError ("producer record refusal missing: " ++ label))
        createDirectory negDir
        -- Missing: the grammar requires an envelope line plus roots.
        expectRefusal "missing record refuses" ""
        expectRefusal "record without roots refuses" ("envelope " ++ shaA ++ "\n")
        -- Malformed first lines the emitter must refuse to write.
        expectRefusal "wrong keyword refuses" ("frontend " ++ shaA ++ "\n" ++ goodRoot ++ "\n")
        expectRefusal "short SHA refuses" ("envelope " ++ take 63 shaA ++ "\n" ++ goodRoot ++ "\n")
        expectRefusal "uppercase SHA refuses"
          ("envelope " ++ map (\c -> if c == 'a' then 'A' else c) shaA ++ "\n" ++ goodRoot ++ "\n")
        -- Malformed roots the emitter must refuse to write.
        expectRefusal "relative root refuses"
          ("envelope " ++ shaA ++ "\n" ++ "nix/store/" ++ replicate 32 'a' ++ "-negative\n")
        expectRefusal "blank line refuses" ("envelope " ++ shaA ++ "\n\n" ++ goodRoot ++ "\n")
        expectRefusal "CR line refuses" ("envelope " ++ shaA ++ "\r\n" ++ goodRoot ++ "\n")
        expectRefusal "duplicate roots refuse" ("envelope " ++ shaA ++ "\n" ++ goodRoot ++ "\n" ++ goodRoot ++ "\n")
        expectRefusal "65 roots refuse" (unlines (("envelope " ++ shaA) : [root i | i <- [1..65]]))
        -- Positive grammar mirror: 64 roots are the finite bound.
        case parseEnvelopeProducerSeeds "negative-fixture" (unlines (("envelope " ++ shaA) : [root i | i <- [1..64]])) of
          Right seeds | envelopeProducerSha256 seeds == shaA && length (envelopeSeedRoots seeds) == 64 ->
            putStrLn "PASS 64-root record is the finite bound"
          _ -> ioError (userError "64-root producer record must parse")
        -- The frozen record itself parses with the independently read SHA.
        realSeeds <- case parseEnvelopeProducerSeeds envelopeRecordPath envelopeRecordText of
          Right seeds | envelopeProducerSha256 seeds == envelopeRecordSha
                      , not (null (envelopeSeedRoots seeds))
                      , length (envelopeSeedRoots seeds) <= 64 -> do
            putStrLn "PASS frozen envelope producer record parses with the independently read SHA"
            pure seeds
          _ -> ioError (userError "frozen envelope producer record must parse with the independently read SHA")
        assert "envelope-capable install carries the producer record" =<< doesFileExist envelopeRecordPath
        -- The frozen seeds are covered by the recorded query closure
        -- (the exact discovery predicate), and a tampered record with
        -- one extra well-formed but uncovered root fails it.
        assert "frozen envelope seeds are covered by the recorded query seeds"
          (seedRootsCoveredBy (envelopeSeedRoots realSeeds) (toolRuntimeSeeds resources))
        assert "frozen envelope seeds are covered by the recorded roots"
          (seedRootsCoveredBy (envelopeSeedRoots realSeeds) (toolRuntimeRoots resources))
        let extraRoot = "/nix/store/" ++ replicate 32 'c' ++ "-noncovering-fixture"
            noncoveringText = "envelope " ++ envelopeRecordSha ++ "\n"
              ++ unlines (envelopeSeedRoots realSeeds ++ [extraRoot])
        writeFile (negDir </> "noncovering-envelope-producer-seeds.txt") noncoveringText
        case parseEnvelopeProducerSeeds "negative-fixture" noncoveringText of
          Right tampered | envelopeSeedRoots tampered == envelopeSeedRoots realSeeds ++ [extraRoot]
                         , not (seedRootsCoveredBy (envelopeSeedRoots tampered) (toolRuntimeSeeds resources))
                         , not (seedRootsCoveredBy (envelopeSeedRoots tampered) (toolRuntimeRoots resources)) ->
            putStrLn "PASS noncovering envelope seeds fail the discovery coverage predicate"
          _ -> ioError (userError "noncovering envelope seeds must fail the coverage predicate")
        -- Stale: a well-formed record bound to different bytes refuses
        -- at verification against the real installed binary.
        let staleSha = badSha envelopeRecordSha
            staleText = "envelope " ++ staleSha ++ "\n" ++ unlines (envelopeSeedRoots realSeeds)
        writeFile (negDir </> "stale-envelope-producer-seeds.txt") staleText
        case parseEnvelopeProducerSeeds "negative-fixture" staleText of
          Right stale | envelopeProducerSha256 stale == staleSha -> pure ()
          _ -> ioError (userError "stale fixture must stay well-formed (grammar passes, bytes differ)")
        stale <- verifyResourceDigests (Just provider)
          (resources { digestRequests = [DigestRequest "native module envelope" (nativeEnvelopePath layout) (Just staleSha)] })
        case stale of
          Left refusal | refusalCode refusal == DigestMismatch && refusalExitCode refusal == 2 ->
            putStrLn "PASS stale envelope producer record refuses at verification"
          _ -> ioError (userError "stale envelope producer record must refuse with DigestMismatch")
  negativeProducerCases
  -- Scope the Hello admission observation: the stale-record probe
  -- above hashed the real envelope through the same provider and
  -- observation file, so earlier lines must not count as Hello
  -- admission evidence. The offset below excludes them; the Hello
  -- assertions then see only hashes the Hello leg itself produced
  -- (its admission hash plus its pre/post use-site recheck).
  preHelloObs <- do
    exists <- doesFileExist (owned </> "digest-observations.txt")
    if exists
      then do
        -- Strict snapshot BEFORE the Hello build appends: a lazy
        -- 'length . lines <$> readFile' would leave the read handle
        -- open across the Hello leg, retaining a read lock and letting
        -- Hello's own lines leak into the offset (misattributing them
        -- to the pre-Hello history, or vice versa). A strict byte read
        -- closes the handle on return; the line count is forced here,
        -- in IO, so the offset below is exactly the pre-Hello history.
        raw <- BS.readFile (owned </> "digest-observations.txt")
        evaluate (countSnapshotLines raw)
      else pure 0
  createDirectory sourceDir
  createDirectory outputDir
  createDirectory unowned
  BS.writeFile sentinel sentinelBytes
  beforeFds <- fds
  copyFile (fixtures </> "Hello.hs") source
  assert "fresh output absent before real source build" . not =<< doesFileExist output
  hello <- run "fresh-hello-spaces-unowned-stage" (req output)
  success "fresh hello" hello
  -- The SHA-bound envelope pin is live, not merely asserted. The
  -- window below is exactly Hello's own evidence, never the whole
  -- history: 'run' already pins Hello's provider-call total at
  -- expectedSuccessDigests, the provider appends exactly one line per
  -- call, and no other leg appends between the strict pre-Hello
  -- snapshot and this read -- so the window must hold exactly that
  -- many lines. A leaked pre-Hello line (e.g. the stale-probe
  -- refusal) or a dropped Hello line fails loudly here instead of
  -- being silently attributed to admission. Within the window,
  -- Pipeline verifies every digest request before the envelope
  -- attempt, so the first envelope line is the admission hash; the
  -- remaining envelope lines are the pre/post use-site recheck over
  -- the same two snapshot requests (admission evidence vs use-site
  -- evidence, never merged). All of them must equal the
  -- independently read record SHA (a stale record would already
  -- have refused at admission, a mid-run swap at the recheck).
  obsText <- readFile (owned </> "digest-observations.txt")
  let helloLines = drop preHelloObs (lines obsText)
      envLines = filter (isInfixOf (nativeEnvelopePath layout)) helloLines
  assert "hello observation window holds exactly hello's own provider lines"
    (length helloLines == expectedSuccessDigests)
  assert "hello admission hashed the installed envelope binary" (not (null envLines))
  -- Note [W230 total envelope window]: total destructuring via uncons;
  -- the preceding/following asserts still fail closed on an empty window.
  let (admissionLine, recheckLines) = case uncons envLines of
        Just pair -> pair
        Nothing -> ("", [])
  assert "hello admission envelope digest equals the frozen producer record SHA"
    (envelopeRecordSha `isInfixOf` admissionLine)
  assert "hello envelope use-site recheck ran after admission" (not (null recheckLines))
  assert "hello envelope use-site recheck agrees with the frozen producer record SHA"
    (all (envelopeRecordSha `isInfixOf`) recheckLines)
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
        _ <- phases linesSeen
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
    -- 'length . lines' semantics over strict bytes: a trailing partial
    -- line still counts (observations are newline-terminated, so this
    -- is the newline count in practice; 10 is '\n').
    -- 'length . lines' semantics over strict bytes: a trailing partial
    -- line still counts (observations are newline-terminated, so this
    -- is the newline count in practice; 10 is '\n').
    -- Note [W230 total snapshot count]: total replacement for partial
    -- Data.ByteString.last on the trailing byte. Agrees with the old
    -- guards on every input -- including [] -- and never throws; the
    -- empty case answers 0 through unsnoc's Nothing.
    countSnapshotLines bs = case BS.unsnoc bs of
      Nothing -> 0
      Just (_, 10) -> BS.count 10 bs
      Just _ -> BS.count 10 bs + 1

-- Note [W230 total newline check]: total replacement for partial
-- Prelude.last when pinning the trailing-newline installer SHA record.
-- Agrees with (last s == '\n') on every nonempty string; answers False
-- on [] instead of throwing.
isNewlineTerminated :: String -> Bool
isNewlineTerminated [] = False
isNewlineTerminated [c] = c == '\n'
isNewlineTerminated (_ : cs) = isNewlineTerminated cs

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
      assert "legacy path carries no boot-library receipt" (jsBootReuse receipt == Nothing)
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
      assert "envelope producer staged argv wraps the observed logical producer argv"
        (maybe False (wrappedAs envArgv) (jsEnvelopeStageArgv receipt))
      case jsBootReuse receipt of
        Nothing -> ioError (userError "native route must carry a boot-library receipt: no legacy fallback")
        Just (BootCompiled _ _ _) -> do
          assert "boot-only compile evidence pins boot docs without entry gate or fresh module" (jsBootArgv receipt == Just expectedBoot)
          assert "boot compile staged argv wraps the observed logical boot argv"
            (maybe False (wrappedAs expectedBoot) (jsBootStageArgv receipt))
        Just reused@(ArchiveReused _ _ docs _ _ copyBytes) -> do
          assert "reuse leg carries no boot compile argv" (jsBootArgv receipt == Nothing)
          assert "reuse leg carries no staged boot argv" (jsBootStageArgv receipt == Nothing)
          assert "reuse receipt carries bound documents" (not (null docs))
          assert "reuse receipt carries positive copied bytes" (copyBytes > 0)
          record <- readFile (bootArchiveShaRecordPath layout)
          -- See Note [W230 total newline check].
          case record of
            sha | length sha == 65 && isNewlineTerminated sha
                && all (`elem` "0123456789abcdef") (take 64 sha)
                && reusedArchiveSha256 reused == take 64 sha -> pure ()
            _ -> ioError (userError "reuse receipt archive digest disagrees with the installer SHA record")
      shaRecord <- readFile (installHome layout </> "libexec/ghc-jvm/sha256sum-path.txt")
      case (envArgv, lines shaRecord) of
        ([t, "--doc", doc, "--source", src, "--out", out, "--sha256sum", sha], [pinned])
          | t == tool && doc == fresh && out == env && takeExtension src == ".hs" && sha == pinned -> pure ()
        _ -> ioError (userError "native envelope Haskell argv shape disagrees")
  assert "exact assembler argv, no duplicated Java" (ac == expectedAC)
  assert "owned stage is adjacent to final output" (takeDirectory stage == takeDirectory output && stage /= output ++ ".stage")
  assert "owned exclusive stage removed after success" . not =<< doesDirectoryExist stage
