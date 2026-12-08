-- SPDX-License-Identifier: Apache-2.0
-- | Driver at-use regression (GOAL29 boot-gate seam): the automatic
-- native-gate entry rechecks the bound boot receipt against a freshly
-- derived context plus freshly re-hashed bytes immediately before the
-- compiler stage, and any drift refuses as 'JarBootJava' with no
-- fallback, never launching the compiler and never publishing.
--
-- Entry under test (read-only, never reimplemented here):
-- 'runSourceToJarAutoAnnouncedTimedWithVerifier' with a REAL temporary
-- installed layout (a filesystem copy of the functional install named
-- by @GHC_JVM_HOME@, made at runtime under an owned temp root),
-- an injectable 'ResourceVerifier' (logs each digest set, then
-- delegates per path to the caller provider) and an injectable
-- 'jrDigestProvider' (real bytes through the install's own recorded
-- digest helper, established @readCreateProcessWithExitCode@ output,
-- never handcrafted crypto).
--
-- Legs (each on a pristine install copy; one full entry run each):
--
-- * positive: unchanged copy reaches the compiler stage (the receipt
--   carries the observed wrapped compiler argv) and publishes the JAR.
-- * negative 1 (self-context drift, NOT boot-doc drift): the provider
--   arms on the final owned boot-bound staged doc copy
--   (@doc-\<n-1\>.json@, the gate's last provider hashing of bound
--   bytes) and, on the next index-path call (the reuse re-verification,
--   which precedes any reuse comparison), appends one byte to the
--   installed index file -- an actual non-document digest dependency
--   that IS included in the recheck. Requires the exact
--   @JarBootJava "boot context or documents changed since validation;
--   refusing reuse"@ refusal, the @Linking@ announcement (the run
--   reached the pre-compiler recheck site), no compiler receipt, and
--   no published output. Ordering is proved from the logged event
--   positions (arm before fire, fire path is the index), never from
--   provider-call totals.
-- * negative 2 (foreign frontend, same docs): on the first frontend
--   provider call (the gate's dependency snapshot, after discovery
--   which calls no provider) the installed index is swapped for a
--   same-docs index naming a foreign frontend, before
--   'bindGateIndex' captures it. Requires the exact @JarBootJava "boot
--   index frontend changed since discovery; refusing"@ refusal, no
--   published output, and no @Compiling@\/@Linking@ announcement. The
--   window is the gate's own order in 'validateBootDocsNative':
--   dependency snapshot batch (frontend first, index snapshot-only)
--   -> 'bindGateSchema' -> 'bindGateIndex', which compares the
--   re-read index against the batch snapshot and the parsed frontend
--   against the batch frontend snapshot. Swapping on the batch's
--   first (frontend) observation therefore lands in the batch's own
--   index snapshot, so the re-read matches and only the frontend
--   identity check refuses. The sole provider callback between the
--   batch and the capture ('bindGateSchema' hashing its staged
--   schema copy) is post-snapshot, so it is not a seam for this
--   refusal: swapping there would refuse with the snapshot-mismatch
--   string instead. The order proof below pins the swap strictly
--   between the batch's frontend and index observations.
--
-- Preserved coverage: existing 'SourceToJarCheck' legs (argv/pure),
-- protected oracle/legacy provider-count assertions, and every
-- existing refusal string are untouched; this module asserts no call
-- totals, only event order plus exact refusal strings.
--
-- Preconditions (Root strict window): @GHC_JVM_HOME@ names a
-- functional install (JDK 25, qualified frontend, envelope-capable
-- with its seeds and digest-helper records); the sandbox executes
-- staged children. Any unmet precondition fails loudly with its
-- reason; nothing is skipped or substituted.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck plus execution are owed to a Root strict window; no
-- GHC\/JVM\/build launch happened here.
module Main where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Exception (IOException, SomeException, throwIO, try)
import qualified Data.ByteString as BS
import Data.Char (isHexDigit)
import Data.Either (partitionEithers)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.List (foldl')
import Data.List (isPrefixOf, tails)
import Data.Maybe (listToMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import DriverBinding (bindSchemaFile, readToolRecord)
import InstalledResources
  ( BootDoc (..)
  , DigestProvider
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , RefusalCode (..)
  , ResourceRefusal (..)
  , bootlibIndex
  , digestPath
  , discoverInstalledResources
  , envelopeSnapshotRequests
  , installLayout
  , parseBootIndex
  )
import Jstg.Json (JVal)
import Pipeline (ResourceVerifier)
import PipelineDigestBatch (validateBatchDigests)
import SourceToJar
  ( Announcer
  , AutoTools (..)
  , JarFailure (..)
  , JarRequest (..)
  , JarSuccess (..)
  , isAsync
  , noTiming
  , renderFailure
  , runSourceToJarAutoAnnouncedTimedWithVerifier
  )
import StagePolicyIO (resolveExecTarget)
import SupervisedCapture (CaptureCaps (..))
import System.Directory
  ( canonicalizePath
  , copyFile
  , createDirectory
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , setPermissions
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files
  ( FileStatus
  , createSymbolicLink
  , getSymbolicLinkStatus
  , isDirectory
  , isRegularFile
  , isSymbolicLink
  , readSymbolicLink
  )
import System.Posix.Process (getProcessID)
import System.Process (proc, readCreateProcessWithExitCode)

-- | Exact refusal strings asserted (each is single-site in SourceToJar:
-- the recheck site and the gate index-binding site respectively).
reuseRefusal :: String
reuseRefusal = "boot context or documents changed since validation; refusing reuse"

foreignFrontendRefusal :: String
foreignFrontendRefusal = "boot index frontend changed since discovery; refusing"

-- | Stage-entry announcements asserted (emitted by the entry itself).
compilingMark, linkingMark :: String
compilingMark = "Compiling "
linkingMark = "Linking "

-- | Caller bounds mirrored from the existing check legs.
maxBytes :: Integer
maxBytes = 1048576

stageTimeoutSecs, stageCpuSecs :: Double
stageTimeoutSecs = 300
stageCpuSecs = 300

-- | Fresh hello main, mirroring @tests/e2e/fixtures-fresh-hello/Hello.hs@.
helloSource :: String
helloSource =
  "-- Driver at-use check hello (shape mirrors the fresh-hello e2e fixture).\n"
    ++ "module Main where\nmain :: IO ()\nmain = putStrLn \"Hello JVM!\"\n"

-- | Ordered probe evidence. Positions in this log prove callback
-- ordering in-test; totals are never asserted.
data ProbeEvent
  = EvVerifier [FilePath]
  | EvProvider FilePath
  | EvSwap FilePath
  | EvMutate FilePath
  deriving (Eq, Show)

-- | Per-leg filesystem trap. 'TrapOff' hashes only; the other two
-- arm once and fire once (spent afterwards, so each leg mutates at
-- most one dependency at exactly one deterministic point).
data TrapArm
  = TrapOff
  | TrapAwaitDocCopy
  | TrapArmed
  | TrapAwaitFrontend
  | TrapSpent
  deriving (Eq, Show)

-- | Everything one leg needs: paths into its pristine install copy,
-- bound inputs, observation refs, and the injected seams.
data LegSetup = LegSetup
  { lsRoot :: !FilePath
  , lsCopy :: !FilePath
  , lsSchema :: !JVal
  , lsSupervisor :: !FilePath
  , lsHelper :: !FilePath
  , lsSource :: !FilePath
  , lsOutput :: !FilePath
  , lsIndex :: !FilePath
  , lsFrontend :: !FilePath
  , lsDocCount :: !Int
  , lsF1 :: !String
  , lsF2 :: !String
  , lsDocs :: ![(FilePath, String)]
  , lsDigestPaths :: ![FilePath]
  , lsOrigText :: !String
  , lsOrigBytes :: !BS.ByteString
  , lsLog :: !(IORef [ProbeEvent])
  , lsAnn :: !(IORef [String])
  , lsTrap :: !(IORef TrapArm)
  , lsTrapErrors :: !(IORef [String])
  }

main :: IO ()
main = do
  failures <- sequence [positiveLeg, negativeReuseLeg, negativeFrontendLeg]
  if sum failures == 0
    then putStrLn "DriverAtUseCheck: all checks passed"
    else do
      hPutStrLn stderr (show (sum failures) ++ " driver at-use check(s) failed")
      exitFailure

check :: String -> [String] -> IO Int
check label problems = do
  case problems of
    [] -> putStrLn ("PASS " ++ label)
    _ -> do
      putStrLn ("FAIL " ++ label)
      mapM_ (putStrLn . ("  - " ++)) problems
  pure (if null problems then 0 else 1)

-- | Positions of matching events in log order (0-based). Order, not
-- totals: callers assert non-emptiness and relative position only.
eventPositions :: (ProbeEvent -> Bool) -> [ProbeEvent] -> [Int]
eventPositions wanted events =
  [i | (i, event) <- zip ([0 ..] :: [Int]) events, wanted event]

isProviderPath :: FilePath -> ProbeEvent -> Bool
isProviderPath path event = case event of
  EvProvider actual -> actual == path
  _ -> False

isDocCopyProvider :: Int -> ProbeEvent -> Bool
isDocCopyProvider total event = case event of
  EvProvider path -> takeFileName path == ("doc-" ++ show (total - 1) ++ ".json")
  _ -> False

isVerifierEvent :: ProbeEvent -> Bool
isVerifierEvent event = case event of
  EvVerifier _ -> True
  _ -> False

isSwapEvent, isMutateEvent :: ProbeEvent -> Bool
isSwapEvent event = case event of
  EvSwap _ -> True
  _ -> False
isMutateEvent event = case event of
  EvMutate _ -> True
  _ -> False

-- Note [Total At-Use Probes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The at-use legs assert event ORDER (positions in the probe log) and
-- single-character lookahead, never bare list projections. The old
-- 'head'/'last' reads over the position lists and the digest/child
-- lookahead threw on the empty shape the guards already excluded;
-- the total readers below make the exclusion explicit instead:
-- 'startsWithSlash'/'startsWithSpace' match the leading constructor,
-- 'firstPosition' reads the head through 'listToMaybe', 'lastPosition'
-- folds once strictly ('Data.List.foldl'') to the final element, and
-- each ordering guard matches on the 'Maybe' pair so the empty shape
-- refuses the comparison instead of throwing. Verdicts are identical
-- to the old guarded partial reads on every input.
-- See Note [Total At-Use Probes].
startsWithSlash :: String -> Bool
startsWithSlash ('/' : _) = True
startsWithSlash _ = False

startsWithSpace :: String -> Bool
startsWithSpace (' ' : _) = True
startsWithSpace _ = False

firstPosition :: [Int] -> Maybe Int
firstPosition = listToMaybe

lastPosition :: [a] -> Maybe a
lastPosition = Data.List.foldl' (\_ pos -> Just pos) Nothing

-- | True when the reuse mutation did NOT fire strictly after the
-- final bound document copy was hashed. Either side missing (the trap
-- never armed or never fired) is 'False'. See Note [Total At-Use Probes].
docCopyOrderBroken :: [Int] -> [Int] -> Bool
docCopyOrderBroken armPoss firePoss =
  case (lastPosition armPoss, firstPosition firePoss) of
    (Just arm, Just fire) -> not (arm < fire)
    _ -> False

-- | True when the frontend swap is mis-ordered against discovery and
-- the gate index capture. Any side missing is 'False'.
-- See Note [Total At-Use Probes].
swapOrderBroken :: [Int] -> [Int] -> [Int] -> Bool
swapOrderBroken swapPoss frontPoss indexPoss =
  case (firstPosition swapPoss, firstPosition frontPoss, firstPosition indexPoss) of
    (Just swap, Just front, Just index) -> not (swap == front + 1 && swap < index)
    _ -> False

-- | True when the swap fired outside the initial dependency snapshot
-- batch. Any side missing is 'False'. See Note [Total At-Use Probes].
swapOutsideBatch :: [Int] -> [Int] -> Bool
swapOutsideBatch batchPoss swapPoss =
  case (firstPosition batchPoss, firstPosition swapPoss) of
    (Just batch, Just swap) -> not (batch < swap)
    _ -> False

-- | One-byte filesystem drift used by the reuse leg.
driftByte :: BS.ByteString
driftByte = BS.pack [0x41]

-- | Flip the head hex digit to a different valid hex digit.
flipHeadHex :: String -> String
flipHeadHex (c : rest) = (if c == 'a' then 'b' else 'a') : rest
flipHeadHex [] = []

-- | Replace the single occurrence of a needle; 'Nothing' unless the
-- needle occurs exactly once (no guessing, no partial rewrite).
replaceOnce :: String -> String -> String -> Maybe String
replaceOnce needle replacement haystack
  | countNeedle needle haystack /= 1 = Nothing
  | otherwise = Just (replaceFirst needle replacement haystack)
  where
    countNeedle :: String -> String -> Int
    countNeedle sub text = length [() | suffix <- tails text, sub `isPrefixOf` suffix]
    replaceFirst :: String -> String -> String -> String
    replaceFirst sub rep text = case stripPrefix sub text of
      Just rest -> rep ++ rest
      Nothing -> case text of
        [] -> []
        (c : cs) -> c : replaceFirst sub rep cs
    stripPrefix :: String -> String -> Maybe String
    stripPrefix [] rest = Just rest
    stripPrefix _ [] = Nothing
    stripPrefix (n : ns) (c : cs)
      | n == c = stripPrefix ns cs
      | otherwise = Nothing

-- | Set up one leg: pristine copy of the functional install, bound
-- inputs, observation refs, and the injected seams. Every anomaly
-- fails fast with its reason; nothing is defaulted or substituted.
-- Once the owned root exists, EVERY failure path (Left or sync
-- exception) first removes the partial tree via 'setupCleaned'; a
-- failed cleanup is appended to the report, never swallowed. The
-- success path keeps the root for the runner's loud-failing teardown.
setupLeg :: String -> TrapArm -> IO (Either String LegSetup)
setupLeg leg initialTrap = do
  homeEnv <- lookupEnv "GHC_JVM_HOME"
  case homeEnv of
    Nothing -> pure (Left "GHC_JVM_HOME is unset; it must name the functional install to copy")
    Just "" -> pure (Left "GHC_JVM_HOME is empty; it must name the functional install to copy")
    Just home -> do
      tmpE <- try (getTemporaryDirectory >>= canonicalizePath) :: IO (Either IOException FilePath)
      case tmpE of
        Left err -> pure (Left ("owned leg root refused: " ++ show err))
        Right tmpParent -> do
          pid <- getProcessID
          let root = tmpParent </> ("driver-at-use-" ++ leg ++ "-" ++ show pid)
              copy = root </> "install"
          made <- try (createDirectory root) :: IO (Either IOException ())
          case made of
            Left err -> pure (Left ("owned leg root refused: " ++ show err))
            Right () -> setupCleaned root $ do
              copied <- tryCopyTree home copy
              case copied of
                Left why -> pure (Left ("install copy refused: " ++ why))
                Right () -> setupBound leg root copy initialTrap

-- | Owned-root cleanup for every setup failure path: after the root
-- is created, ANY failure (Left or sync exception) first removes the
-- partial owned tree, then reports. A cleanup failure is appended to
-- the report (never swallowed); async cancellations rethrow after
-- cleanup, like the leg runner. The success path keeps the root for
-- the runner's loud-failing teardown.
setupCleaned :: FilePath -> IO (Either String LegSetup) -> IO (Either String LegSetup)
setupCleaned root action = do
  outcome <- try action :: IO (Either SomeException (Either String LegSetup))
  case outcome of
    Left err
      | isAsync err -> do
          _ <- try (removeDirectoryRecursive root) :: IO (Either IOException ())
          throwIO err
      | otherwise -> do
          cleanupE <- try (removeDirectoryRecursive root) :: IO (Either IOException ())
          case cleanupE of
            Left cerr ->
              pure (Left ("setup threw: " ++ show err ++ "; setup cleanup refused (owned scratch leaked): " ++ show cerr))
            Right () -> pure (Left ("setup threw: " ++ show err))
    Right (Left why) -> do
      cleanupE <- try (removeDirectoryRecursive root) :: IO (Either IOException ())
      case cleanupE of
        Left cerr ->
          pure (Left (why ++ "; setup cleanup refused (owned scratch leaked): " ++ show cerr))
        Right () -> pure (Left why)
    Right (Right st) -> pure (Right st)

setupBound :: String -> FilePath -> FilePath -> TrapArm -> IO (Either String LegSetup)
setupBound leg root copy initialTrap = do
  supE <- readToolRecord copy "supervisor-path.txt"
  case supE of
    Left why -> pure (Left ("supervisor record refused: " ++ why))
    Right sup -> do
      shaE <- readToolRecord copy "sha256sum-path.txt"
      case shaE of
        Left why -> pure (Left ("digest helper record refused: " ++ why))
        Right helper -> do
          supT <- resolveExecTarget sup
          case supT of
            Left why -> pure (Left ("supervisor unresolvable: " ++ why))
            Right _ -> do
              shaT <- resolveExecTarget helper
              case shaT of
                Left why -> pure (Left ("digest helper unresolvable: " ++ why))
                Right _ -> do
                  -- The copy's own schema is both the caller file and
                  -- the installed file: byte equality holds by
                  -- construction, while the pinned digest and the
                  -- parse still run through the established seam.
                  let schemaPath = validatorSchema (installLayout copy)
                      provider path = hashBytes helper path
                  bindE <- bindSchemaFile maxBytes schemaPath provider schemaPath
                  case bindE of
                    Left why -> pure (Left why)
                    Right schemaVal -> setupDiscovered leg root copy sup helper schemaVal initialTrap

-- | Hash real file bytes through the install's own recorded digest
-- helper. Established tool output only; no hash is computed here.
hashBytes :: FilePath -> FilePath -> IO (Either String String)
hashBytes helper path = do
  spawned <- try (readCreateProcessWithExitCode (proc helper [path]) "") :: IO (Either IOException (ExitCode, String, String))
  case spawned of
    Left err -> pure (Left ("digest helper failed for " ++ path ++ ": " ++ show err))
    Right (exitCode, out, _) -> case exitCode of
      ExitSuccess -> case span isHexDigit out of
        (token, rest)
          | length token == 64 && startsWithSpace rest -> pure (Right token)
          | otherwise -> pure (Left ("digest helper returned unparsable output for " ++ path))
      ExitFailure code -> pure (Left ("digest helper exited " ++ show code ++ " for " ++ path))

-- | Finish setup from the copy: discovery, index binding, envelope
-- precondition, hello source, and the observation refs.
setupDiscovered :: String -> FilePath -> FilePath -> FilePath -> FilePath -> JVal -> TrapArm -> IO (Either String LegSetup)
setupDiscovered _leg root copy sup helper schemaVal initialTrap = do
  discoE <- discoverInstalledResources (Just copy)
  case discoE of
    Left refusal -> pure (Left ("install copy discovery refused: " ++ show refusal))
    Right disco -> do
      let layout = discoveredLayout disco
          indexPath = bootlibIndex layout
          frontendPath = frontendExe layout
          docs = [(bootPath doc, bootSha256 doc) | doc <- bootDocs disco]
      case bootDocs disco of
        [] -> pure (Left "install copy lists no boot documents; at-use legs need at least one bound document")
        _ -> do
          indexE <- readBoundedInput maxBytes indexPath
          case indexE of
            Left failure -> pure (Left ("install copy index unreadable: " ++ show failure))
            Right bounded -> do
              let origText = decodedText bounded
              case parseBootIndex indexPath origText of
                Left refusal -> pure (Left ("install copy index unparsable: " ++ show refusal))
                Right (frontHash, parsedDocs)
                  | [(bootPath doc, bootSha256 doc) | doc <- parsedDocs] /= docs ->
                      pure (Left "install copy index documents disagree with discovery; refusing inconsistent copy")
                  | otherwise -> do
                      let f1 = frontHash
                          f2 = flipHeadHex f1
                      if length f1 /= 64 || not (all isHexDigit f1) || f2 == f1
                        then pure (Left "install copy frontend hash is not a 64-digit hex value; refusing")
                        else do
                          origBytes <- BS.readFile indexPath
                          case envelopeSnapshotRequests disco of
                            snapReqs
                              | length snapReqs /= 2 ->
                                  pure (Left "install copy is not envelope-capable; the automatic entry fails closed without the envelope snapshots")
                              | indexPath `notElem` map digestPath (digestRequests disco) ->
                                  pure (Left "install copy index is not among digestRequests; at-use legs need it in the recheck set")
                              | otherwise -> do
                                  let sourcePath = root </> "Main.hs"
                                      outPath = root </> "out.jar"
                                  BS.writeFile sourcePath (Encoding.encodeUtf8 (Text.pack helloSource))
                                  logRef <- newIORef []
                                  annRef <- newIORef []
                                  trapRef <- newIORef initialTrap
                                  trapErrRef <- newIORef []
                                  pure (Right (LegSetup root copy schemaVal sup helper sourcePath outPath indexPath frontendPath (length docs) f1 f2 docs (map digestPath (digestRequests disco)) origText origBytes logRef annRef trapRef trapErrRef))

-- | Copy an install tree, preserving symlinks and executable bits.
-- Anything that is not a directory, symlink, or regular file
-- refuses loudly instead of being skipped or substituted.
tryCopyTree :: FilePath -> FilePath -> IO (Either String ())
tryCopyTree src dst = do
  outcome <- try (copyTree src dst) :: IO (Either IOException ())
  case outcome of
    Left err -> pure (Left (show err))
    Right () -> pure (Right ())

copyTree :: FilePath -> FilePath -> IO ()
copyTree src dst = do
  status <- getSymbolicLinkStatus src
  if isSymbolicLink status
    then do
      target <- readSymbolicLink src
      createSymbolicLink target dst
    else
      if isDirectory status
        then do
          createDirectory dst
          entries <- listDirectory src
          mapM_ (\entry -> copyTree (src </> entry) (dst </> entry)) entries
        else
          if isRegularFile status
            then do
              copyFile src dst
              perms <- getPermissions src
              setPermissions dst perms
            else ioError (userError ("refusing to copy special file: " ++ src))

-- | The injected announcer: records every stage-entry announcement.
legAnnounce :: LegSetup -> Announcer
legAnnounce st message = modifyIORef' (lsAnn st) (++ [message])

-- | The injected digest provider: logs every call, applies the leg's
-- one-shot filesystem trap at its deterministic trigger point, then
-- hashes real bytes through the install's own digest helper.
legProvider :: LegSetup -> DigestProvider
legProvider st path = do
  modifyIORef' (lsLog st) (++ [EvProvider path])
  trap <- readIORef (lsTrap st)
  case trap of
    TrapAwaitFrontend
      | path == lsFrontend st -> do
          swapE <- fireFrontendSwap st
          case swapE of
            Left why -> modifyIORef' (lsTrapErrors st) (++ ["frontend swap trap failed: " ++ why])
            Right _ -> pure ()
          hashBytes (lsHelper st) path
    TrapAwaitDocCopy
      | takeFileName path == ("doc-" ++ show (lsDocCount st - 1) ++ ".json") -> do
          writeIORef (lsTrap st) TrapArmed
          hashBytes (lsHelper st) path
    TrapArmed
      | path == lsIndex st -> do
          mutateE <- fireReuseMutate st
          case mutateE of
            Left why -> modifyIORef' (lsTrapErrors st) (++ ["reuse mutate trap failed: " ++ why])
            Right () -> pure ()
          hashBytes (lsHelper st) path
    _ -> hashBytes (lsHelper st) path

-- | The injected resource verifier: logs the requested digest set in
-- order, then delegates per path to the caller provider and checks
-- the batch through the established helper. The trap lives in the
-- provider, so gate and reuse snapshots both flow through it.
legVerifier :: LegSetup -> ResourceVerifier
legVerifier st found = do
  let reqs = digestRequests found
      paths = map digestPath reqs
  modifyIORef' (lsLog st) (++ [EvVerifier paths])
  hashed <- mapM (legProvider st) paths
  case partitionEithers (zipWith tag paths hashed) of
    (firstProblem : _, _) -> pure (Left (ResourceRefusal DigestUnavailable (fst firstProblem) (snd firstProblem)))
    ([], good) -> pure (validateBatchDigests reqs good)
  where
    tag :: FilePath -> Either String String -> Either (FilePath, String) String
    tag path hashed = case hashed of
      Left why -> Left (path, why)
      Right sha -> Right sha

-- | Mutation gate: the index may only be touched when it resolves
-- to a regular non-symlink file strictly under the owned install
-- copy. The copied tree preserves symlinks, so the path is
-- canonicalized first: a copied symlink (or a symlinked ancestor)
-- escaping to the external install refuses instead of being
-- followed by the byte write. Unsafe layouts refuse loudly through
-- the trap error channel; nothing is written.
requireOwnedIndexFile :: LegSetup -> IO (Either String ())
requireOwnedIndexFile st = do
  copyE <- try (canonicalizePath (lsCopy st)) :: IO (Either IOException FilePath)
  case copyE of
    Left err -> pure (Left ("refusing index mutation: cannot canonicalize owned copy " ++ lsCopy st ++ ": " ++ show err))
    Right copyCanon -> do
      indexE <- try (canonicalizePath (lsIndex st)) :: IO (Either IOException FilePath)
      case indexE of
        Left err -> pure (Left ("refusing index mutation: cannot canonicalize index path " ++ lsIndex st ++ ": " ++ show err))
        Right canon
          | not (underCopy copyCanon canon) ->
              pure (Left ("refusing index mutation outside the owned copy: " ++ canon))
          | otherwise -> do
              statusE <- try (getSymbolicLinkStatus (lsIndex st)) :: IO (Either IOException FileStatus)
              case statusE of
                Left err -> pure (Left ("refusing index mutation: cannot inspect index path " ++ lsIndex st ++ ": " ++ show err))
                Right status
                  | isSymbolicLink status ->
                      pure (Left ("refusing index mutation through a symlink: " ++ lsIndex st))
                  | not (isRegularFile status) ->
                      pure (Left ("refusing index mutation of a non-regular index file: " ++ lsIndex st))
                  | otherwise -> pure (Right ())

-- | Strict containment: the child must name a path below the parent
-- directory, never the parent itself and never a sibling sharing a
-- string prefix.
underCopy :: FilePath -> FilePath -> Bool
underCopy parent child
  | parent == "/" = startsWithSlash child
  | otherwise =
      let rest = drop (length parent) child
      in parent `isPrefixOf` child && startsWithSlash rest

-- | Negative-2 trigger: swap the installed index for the
-- same-docs foreign-frontend index, then keep hashing real bytes.
-- The current bytes must still equal the discovery-time bytes, and
-- the spliced index must re-parse to the foreign frontend with the
-- same documents; anything else leaves the file untouched and
-- reports the trap failure through the provider result.
fireFrontendSwap :: LegSetup -> IO (Either String String)
fireFrontendSwap st = do
  owned <- requireOwnedIndexFile st
  case owned of
    Left why -> pure (Left why)
    Right () -> do
      currentE <- readBoundedInput maxBytes (lsIndex st)
      case currentE of
        Left failure -> pure (Left ("swap trap index unreadable: " ++ show failure))
        Right bounded
          | decodedText bounded /= lsOrigText st ->
              pure (Left "swap trap index changed before the trap fired; refusing to swap over unknown bytes")
          | otherwise -> case replaceOnce (lsF1 st) (lsF2 st) (lsOrigText st) of
              Nothing -> pure (Left "swap trap frontend hash is not unique in the index; refusing to guess")
              Just swapped -> case parseBootIndex (lsIndex st) swapped of
                Left refusal -> pure (Left ("swap trap index re-parse refused: " ++ show refusal))
                Right (parsedFront, parsedDocs)
                  | parsedFront /= lsF2 st ->
                      pure (Left "swap trap re-parse frontend mismatch; refusing to write")
                  | [bootPath doc | doc <- parsedDocs] /= [docPath | (docPath, _) <- lsDocs st] ->
                      pure (Left "swap trap re-parse documents mismatch; refusing to write")
                  | otherwise -> do
                      BS.writeFile (lsIndex st) (Encoding.encodeUtf8 (Text.pack swapped))
                      modifyIORef' (lsLog st) (++ [EvSwap (lsIndex st)])
                      writeIORef (lsTrap st) TrapSpent
                      pure (Right (lsF2 st))

-- | Negative-1 trigger: append one byte to the installed index file
-- (an actual non-document digest dependency inside the recheck set),
-- after confirming the gate still sees the discovery-time bytes.
fireReuseMutate :: LegSetup -> IO (Either String ())
fireReuseMutate st = do
  owned <- requireOwnedIndexFile st
  case owned of
    Left why -> pure (Left why)
    Right () -> do
      current <- BS.readFile (lsIndex st)
      if current /= lsOrigBytes st
        then pure (Left "mutate trap index changed before the trap fired; refusing to mutate over unknown bytes")
        else do
          BS.appendFile (lsIndex st) driftByte
          modifyIORef' (lsLog st) (++ [EvMutate (lsIndex st)])
          writeIORef (lsTrap st) TrapSpent
          pure (Right ())

-- | The request one leg runs: immutable in-call inputs only. The
-- request and the resolved java path are never mutated mid-run;
-- drift is exercised purely through the installed filesystem copy.
legRequest :: LegSetup -> JarRequest
legRequest st =
  JarRequest
    { jrHome = Just (lsCopy st)
    , jrDigestProvider = Just (legProvider st)
    , jrSchema = lsSchema st
    , jrMaxJstgBytes = maxBytes
    , jrSupervisor = lsSupervisor st
    , jrTimeoutSecs = stageTimeoutSecs
    , jrCpuSecs = stageCpuSecs
    , jrCaps = CaptureCaps 4096 4096 4096 4096
    , jrSource = lsSource st
    , jrSourceDisplay = lsSource st
    , jrDriverCwd = takeDirectory (lsSource st)
    , jrOutput = lsOutput st
    , jrOpt = "-O0"
    , jrFrontendChecks = []
    , jrPrune = False
    , jrSaveMainJstg = Nothing
    , jrCompileOnly = False
    , jrExtraSources = []
    , jrFrontendArgs = []
    , jrOutputDir = Nothing
    , jrHidir = Nothing
    , jrOdir = Nothing
    , jrHiedir = Nothing
    , jrOutputExplicit = False
    }

-- | Run one leg: set up a pristine copy, run the entry, collect the
-- observations, then remove the owned root. Genuine async cancels
-- propagate (a killed run stays killed) after owned cleanup; every
-- other exception becomes a leg failure value. A failed teardown
-- fails the leg: owned scratch must not leak.
runOneLeg
  :: String
  -> TrapArm
  -> (LegSetup -> Either JarFailure (JarSuccess, Maybe ()) -> [ProbeEvent] -> [String] -> Bool -> BS.ByteString -> IO [String])
  -> IO Int
runOneLeg leg initialTrap judge = do
  setupE <- setupLeg leg initialTrap
  case setupE of
    Left why -> check leg ["setup refused: " ++ why]
    Right st -> do
      -- Observations that live under the owned root (published
      -- output, post-run index bytes) are collected BEFORE the
      -- teardown removes the root; refs survive it.
      runE <- try (runCollected st) :: IO (Either SomeException (Either JarFailure (JarSuccess, Maybe ()), Bool, BS.ByteString))
      teardownE <- try (removeDirectoryRecursive (lsRoot st)) :: IO (Either IOException ())
      case (runE, teardownE) of
        (Left err, _) | isAsync err -> throwIO err
        (Left err, Right ()) -> check leg ["entry or observation read threw: " ++ show err]
        (Right (outcome, outExists, postBytes), Right ()) -> do
          events <- readIORef (lsLog st)
          anns <- readIORef (lsAnn st)
          trapErrs <- readIORef (lsTrapErrors st)
          problems <- judge st outcome events anns outExists postBytes
          mapM_ (\diag -> putStrLn ("  leg " ++ leg ++ ": " ++ diag)) (legDiagnostics st outcome events anns outExists)
          check leg (["trap error: " ++ why | why <- trapErrs] ++ problems)
        (Left err, Left terr) ->
          check leg ["entry or observation read threw: " ++ show err, "teardown refused (owned scratch leaked): " ++ show terr]
        (Right _, Left terr) ->
          check leg ["teardown refused (owned scratch leaked): " ++ show terr]
  where
    -- The automatic single-worker entry with the injected verifier,
    -- plus the root-owned observations. 'Maybe ()' stands in for the
    -- packed receipt: the positive leg proves the launch through the
    -- observed compiler argv in the receipt, not through the packed
    -- value.
    runCollected :: LegSetup -> IO (Either JarFailure (JarSuccess, Maybe ()), Bool, BS.ByteString)
    runCollected st = do
      outcome <- runSourceToJarAutoAnnouncedTimedWithVerifier Nothing noTiming (legVerifier st) (legAnnounce st) AutoTools (legRequest st)
      outExists <- doesFileExist (lsOutput st)
      postBytes <- BS.readFile (lsIndex st)
      pure (fmap (\(success, _) -> (success, Nothing)) outcome, outExists, postBytes)

-- | Diagnostics printed per leg for Root iteration (never asserted).
legDiagnostics :: LegSetup -> Either JarFailure (JarSuccess, Maybe ()) -> [ProbeEvent] -> [String] -> Bool -> [String]
legDiagnostics st outcome events anns outExists =
  [ "outcome: " ++ either renderFailure (\(success, _) -> "Right bytes=" ++ show (jsBytes success)) outcome
  , "output-exists: " ++ show outExists
  , "announcements: " ++ show anns
  , "event-count: " ++ show (length events)
  , "swap-positions: " ++ show (eventPositions isSwapEvent events)
  , "mutate-positions: " ++ show (eventPositions isMutateEvent events)
  , "doc-copy-positions: " ++ show (eventPositions (isDocCopyProvider (lsDocCount st)) events)
  , "index-provider-positions: " ++ show (eventPositions (isProviderPath (lsIndex st)) events)
  , "frontend-provider-positions: " ++ show (eventPositions (isProviderPath (lsFrontend st)) events)
  ]

-- | Positive leg: the unchanged copy reaches the compiler stage (the
-- receipt carries the observed wrapped compiler argv) and publishes.
positiveLeg :: IO Int
positiveLeg = runOneLeg "positive" TrapOff judgePositive

judgePositive :: LegSetup -> Either JarFailure (JarSuccess, Maybe ()) -> [ProbeEvent] -> [String] -> Bool -> BS.ByteString -> IO [String]
judgePositive _ outcome events anns outExists _ = pure (concat [outcomeProblems, receiptProblems, annProblems, logProblems, trapProblems])
  where
    outcomeProblems = case outcome of
      Left failure -> ["expected publication, got refusal: " ++ renderFailure failure]
      Right _ -> ["output file missing despite publication receipt" | not outExists]
    receiptProblems = case outcome of
      Left _ -> []
      Right (success, _) -> concat
        [ case jsCompileStageArgv success of
            Just _ -> []
            Nothing -> ["compiler stage never observed (no wrapped compiler argv in receipt)"]
        , ["published byte count is not positive: " ++ show (jsBytes success) | jsBytes success <= 0]
        ]
    annProblems =
      ["missing Compiling announcement" | not (any (isPrefixOf compilingMark) anns)]
        ++ ["missing Linking announcement" | not (any (isPrefixOf linkingMark) anns)]
    logProblems = ["no provider callbacks observed" | not (any isProv events)]
      where
        isProv event = case event of
          EvProvider _ -> True
          _ -> False
    trapProblems = ["unexpected filesystem trap fired" | any isSwapEvent events || any isMutateEvent events]

-- | Negative-1 leg: non-document drift between gate binding and reuse
-- refuses at the recheck with the compiler never launched.
negativeReuseLeg :: IO Int
negativeReuseLeg = runOneLeg "negative-reuse" TrapAwaitDocCopy judgeReuse

judgeReuse :: LegSetup -> Either JarFailure (JarSuccess, Maybe ()) -> [ProbeEvent] -> [String] -> Bool -> BS.ByteString -> IO [String]
judgeReuse st outcome events anns outExists postBytes =
  pure (concat [outcomeProblems, outProblems, annProblems, orderProblems, swapProblems, driftProblems])
  where
    outcomeProblems
      | outcome == Left (JarBootJava reuseRefusal) = []
      | otherwise =
          ["expected reuse refusal, got: " ++ either renderFailure (\(success, _) -> "publication bytes=" ++ show (jsBytes success)) outcome]
    outProblems = ["output was published despite the reuse refusal" | outExists]
    annProblems =
      ["missing Linking announcement (the run never reached the pre-compiler recheck site)" | not (any (isPrefixOf linkingMark) anns)]
    armPoss = eventPositions (isDocCopyProvider (lsDocCount st)) events
    firePoss = eventPositions (== EvMutate (lsIndex st)) events
    orderProblems =
      ["final bound doc copy was never hashed (the trap never armed)" | null armPoss]
        ++ ["reuse mutation never fired" | null firePoss]
        ++ ["mutation did not follow the final bound doc copy" | docCopyOrderBroken armPoss firePoss]
    swapProblems = ["unexpected frontend swap in the reuse leg" | any isSwapEvent events]
    driftProblems
      | postBytes == BS.append (lsOrigBytes st) driftByte = []
      | otherwise = ["installed index does not carry the appended drift byte (no real filesystem drift)"]

-- | Negative-2 leg: a same-docs foreign-frontend index swapped in
-- after discovery but before gate index capture refuses.
negativeFrontendLeg :: IO Int
negativeFrontendLeg = runOneLeg "negative-frontend" TrapAwaitFrontend judgeFrontend

judgeFrontend :: LegSetup -> Either JarFailure (JarSuccess, Maybe ()) -> [ProbeEvent] -> [String] -> Bool -> BS.ByteString -> IO [String]
judgeFrontend st outcome events anns outExists postBytes =
  pure (concat [outcomeProblems, outProblems, annProblems, orderProblems, swapProblems, parseProblems])
  where
    parseProblems = case Encoding.decodeUtf8' postBytes of
      Left err -> ["post-run index is not strict UTF-8: " ++ show err]
      Right text -> case parseBootIndex (lsIndex st) (Text.unpack text) of
        Left refusal -> ["post-run index unparsable: " ++ show refusal]
        Right (parsedFront, parsedDocs)
          | parsedFront /= lsF2 st -> ["post-run index frontend is not the foreign frontend"]
          | [bootPath doc | doc <- parsedDocs] /= [docPath | (docPath, _) <- lsDocs st] ->
              ["post-run index documents changed (the swap must keep the same docs)"]
          | otherwise -> []
    outcomeProblems
      | outcome == Left (JarBootJava foreignFrontendRefusal) = []
      | otherwise =
          ["expected foreign-frontend refusal, got: " ++ either renderFailure (\(success, _) -> "publication bytes=" ++ show (jsBytes success)) outcome]
    outProblems = ["output was published despite the foreign-frontend refusal" | outExists]
    annProblems =
      ["run passed the gate (unexpected stage announcement): " ++ show anns
      | any (isPrefixOf compilingMark) anns || any (isPrefixOf linkingMark) anns]
    swapPoss = eventPositions (== EvSwap (lsIndex st)) events
    frontPoss = eventPositions (isProviderPath (lsFrontend st)) events
    indexPoss = eventPositions (isProviderPath (lsIndex st)) events
    batchPoss = eventPositions isVerifierEvent events
    orderProblems =
      ["frontend swap never fired" | null swapPoss]
        ++ ["frontend swap fired more than once" | length swapPoss /= 1]
        ++ ["foreign frontend equals the discovery frontend" | lsF2 st == lsF1 st]
        ++ ["gate dependency snapshot did not run exactly once before the refusal" | length batchPoss /= 1]
        ++ ["frontend was not observed exactly once before the refusal" | length frontPoss /= 1]
        ++ ["gate index capture was not observed exactly once" | length indexPoss /= 1]
        ++ ["swap is not ordered after discovery and before gate index capture"
           | swapOrderBroken swapPoss frontPoss indexPoss]
        ++ ["swap is not inside the initial dependency snapshot batch"
           | swapOutsideBatch batchPoss swapPoss]
    swapProblems = ["unexpected index mutation in the frontend leg" | any isMutateEvent events]
