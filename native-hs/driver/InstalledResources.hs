-- SPDX-License-Identifier: Apache-2.0
-- | Read-only discovery of the CURRENT installed compiler layout.
--
-- Mirrors scripts/ghc_jvm.py and compiler/driver/Resources.java; this is
-- a composable native driver seam, not another compiler pipeline. Uses the
-- provisioned base, directory, filepath and unix boot packages and Jstg.Json.
-- No processes, Java, frontend, native libraries or Python are executed.
--
-- A 'DiscoveredResources' is STRUCTURALLY checked, never admitted for use:
-- all bytes still need digest checks, Java must be probed for major 25,
-- and native production validation remains the caller's responsibility.
-- 'verifyResourceDigests' requires a caller-supplied established raw-byte
-- SHA-256 provider. It does not implement crypto or assume a missing
-- provider succeeded. Even its result is an integrity snapshot, not proof
-- of compiler/RTS compatibility or semantic validation. Recheck bindings
-- at use time if concurrent modification is possible (no filesystem locks).
module InstalledResources
  ( DiscoveryInput (..), DiscoveredResources (..), InstalledLayout (..)
  , JavaBinding (..), ResourceRefusal (..), RefusalCode (..)
  , BootDoc (..), DigestRequest (..), DigestSnapshot (..), DigestProvider
  , PlannerResource (..), parsePlannerSha256, discoverPlannerResource
  , BootArchiveConfig (..), discoverBootArchiveConfig
  , bootArchiveWriterVersion, parseBootArchiveShaRecord
  , bootArchiveManifestPath, bootArchiveFilePath
  , bootArchiveShaRecordPath, bootArchiveReceiptRecordPath
  , bootNativeReceiptPath, bootNativeReceiptShaRecordPath
  , parseBootNativeReceiptShaRecord
  , nativeEnvelopePath, envelopeSnapshotRequests
  , expectedProfile, schemaSha256, installLayout, selectInstallHome
  , parseBootIndex, parseFrontendTools, parseToolRuntimeRoots, seedRootsCoveredBy
  , BootConsumerRecord (..), parseBootConsumerRecord
  , checkBootConsumerProducer, authorizeBootConsumer
  , bootConsumerFileName, bootConsumerRecordPath, hasBootConsumerBridge
  , FrontendProducerSeeds (..), parseFrontendProducerSeeds
  , EnvelopeProducerSeeds (..), parseEnvelopeProducerSeeds
  , FrontendProjectedSeeds (..), parseFrontendProjectedSeeds
  , VerifiedFrontendProjectedSeeds (..), verifyFrontendProjectedSeeds
  , resolveProjectedLibdir
  , ProjectedFileClass (..), ProjectedBuildStep (..), ProjectedSeedBuild (..)
  , ProjectedPolicy (..), projectedBuildOrder, pinnedGhcPkgOf, projectedTreeRelpath
  , deriveBuildPlan, applyRewriteRule
  , validateNoUnresolvedAbsolutes, verifyProjectedOutputHashes
  , ProjectedStageLimits (..), maxProjectedFileBytes, maxProjectedTotalBytes
  , defaultProjectedStageLimits
  , ProjectedRecacheRequest (..), ProjectedRecacheReceipt (..), ProjectedRecacheRunner
  , ProjectedOps (..), ProjectedBuildReceipt (..), executeProjectedBuild
  , discoverInstalledResources
  , discoverInstalledResourcesAt, verifyResourceDigests, refusalExitCode
  , bootValidationObligation, noteBootValidation
  ) where

import Control.Exception (Exception, IOException, SomeAsyncException, SomeException, evaluate, fromException, mask, onException, throwIO, try)
import Control.Monad (forM, unless, when)
import Data.Bits ((.&.), (.|.))
import Data.Char (isSpace, ord)
import Data.List (isInfixOf, isPrefixOf, sort, stripPrefix)
import Jstg.Json (JVal (..), parseJson)
import System.Directory
  ( canonicalizePath, doesDirectoryExist, doesFileExist, getPermissions
  , makeAbsolute, readable )
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath
  ( (</>), isAbsolute, makeRelative, normalise, searchPathSeparator, splitDirectories
  , takeDirectory, takeFileName )
import System.IO
  ( IOMode (ReadMode), hFileSize, hGetContents, hSetEncoding, utf8, withFile )
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
  ( FileStatus, fileMode, getFileStatus, getSymbolicLinkStatus
  , groupExecuteMode, isDirectory, isRegularFile
  , otherExecuteMode, ownerExecuteMode )

data RefusalCode = MissingResource | UnreadableResource | MalformedResource
  | IncompatibleResource | InvalidResourcePath | DigestUnavailable | DigestMismatch
  deriving (Eq, Show)

data ResourceRefusal = ResourceRefusal
  { refusalCode :: RefusalCode, refusalPath :: FilePath, refusalDetail :: String }
  deriving (Eq, Show)
instance Exception ResourceRefusal

refusalExitCode :: ResourceRefusal -> Int
refusalExitCode _ = 2

-- B3: sorted-set helpers over 'Data.List.sort' (base only: the pinned
-- Makefile check closures expose no 'containers' package, so 'Set' is
-- unavailable here). All three replace quadratic 'nub'/'elem' scans
-- with O(n log n) sorted passes and are total on every input.
--
-- 'dedupSorted' sorts and drops adjacent duplicates; 'hasNoDups'
-- reports duplication without building the deduplicated list;
-- 'subsetSorted' is the merge-join coverage check.
dedupSorted :: Ord a => [a] -> [a]
dedupSorted = go . sort
  where
    go [] = []
    go [x] = [x]
    go (x : y : rest)
      | x == y = go (y : rest)
      | otherwise = x : go (y : rest)

-- B3: duplicate detector over one sorted pass. Replaces
-- 'length (nub xs) == length xs' without the quadratic scan or the
-- intermediate duplicate-free copy.
hasNoDups :: Ord a => [a] -> Bool
hasNoDups = go . sort
  where
    go [] = True
    go [_] = True
    go (x : y : rest) = x /= y && go (y : rest)

-- B3: merge-join subset check replacing 'all (`elem` roots)'. The
-- root side is consumed only on a strict greater-than step, so
-- duplicate seeds keep the exact 'all/elem' meaning while both sides
-- are each sorted once.
subsetSorted :: Ord a => [a] -> [a] -> Bool
subsetSorted seeds roots = go (sort seeds) (sort roots)
  where
    go [] _ = True
    go _ [] = False
    go seedsSorted@(s : ss) rootsSorted@(r : rs) = case compare s r of
      LT -> False
      EQ -> go ss rootsSorted
      GT -> go seedsSorted rs

-- B3: shared shape check for the fixed 65-byte "<64 lowercase hex>LF"
-- installer records (planner, boot-archive, receipt). Replaces the
-- old 'length raw == 65 && last raw == ...' partial-function shape
-- with one total 'splitAt' pass; 'isSha' still enforces hex/length.
isFixedShaRecord :: String -> Bool
isFixedShaRecord raw = case splitAt 64 raw of
  (hex, ['\n']) -> isSha hex
  _ -> False

-- | Expected profile, NOT inferred from the host or an unverified jar.
-- The @ghc_jvm_link_schema=3@ row is exact, not optional: the real
-- emitters (@emit_boot_archive_manifest.py@ and
-- @refresh_boot_archive.profile_entries@) unconditionally bind that
-- INV-COMP-008 epoch, so a consumer expectation without it (or with a
-- stale @2@) can never equal a freshly emitted manifest. Absent, @2@,
-- or any other value therefore refuses as stale at the exact-profile
-- check in 'BootArchiveReuse.checkManifestBindings'.
expectedProfile :: [(String, String)]
expectedProfile =
  [ ("source_profile", "stable-ghc-9.14"), ("ghc_version", "9.14")
  , ("base", "4.22.0.0"), ("jstg_abi", "jstg-2.2-draft")
  , ("rts_abi", "ghc-jvm-rts-0.4-draft"), ("jdk_profile", "jdk-25")
  , ("machine_model", "jvm64"), ("word_bits", "64")
  , ("ghc_jvm_link_schema", "3") ]

-- | Existing validator's immutable schema contract, not a generated golden.
schemaSha256 :: String
schemaSha256 = "840136148b7124c029c24a406103bbae27c04aa0a3d91cf5877179ddf357c2fd"

data DiscoveryInput = DiscoveryInput
  { explicitHome :: Maybe FilePath, environmentHome :: Maybe FilePath
  , environmentJavaHome :: Maybe FilePath, callerExecutable :: FilePath }
  deriving (Eq, Show)

data InstalledLayout = InstalledLayout
  { installHome :: FilePath, frontendExe :: FilePath, compilerJar :: FilePath
  , rtsJar :: FilePath, bcprovJar :: FilePath, validatorJar :: FilePath
  , rtsClasses :: FilePath
  , nativeDir :: FilePath, licensesDir :: FilePath, validatorSchema :: FilePath
  , bootlibIndex :: FilePath, jdkRecord :: FilePath, frontendToolsRecord :: FilePath
  , toolRuntimeRootsRecord :: FilePath, toolRuntimeSeedsRecord :: FilePath
  , frontendProducerSeedsRecord :: FilePath }
  deriving (Eq, Show)

data JavaBinding = AmbientJava FilePath | RecordedJava FilePath | SearchPathJava
  deriving (Eq, Show)

data BootDoc = BootDoc { bootPath :: FilePath, bootSha256 :: String }
  deriving (Eq, Show)

data DigestRequest = DigestRequest
  { digestLabel :: String, digestPath :: FilePath, expectedSha256 :: Maybe String }
  deriving (Eq, Show)

data DigestSnapshot = DigestSnapshot
  { snapshotRequest :: DigestRequest, snapshotSha256 :: String }
  deriving (Eq, Show)

type DigestProvider = FilePath -> IO (Either String String)

-- | Integrity-bound executable for a selected native metadata-pruning call.
-- This is not a runnability, ABI, or semantic qualification receipt. The
-- caller binds the returned executable into its existing stage policy and
-- rechecks these snapshots at use if concurrent modification is possible.
data PlannerResource = PlannerResource
  { plannerExecutable :: FilePath
  , plannerExpectedSha256 :: String
  , plannerDigestSnapshots :: [DigestSnapshot] }
  deriving (Eq, Show)

data DiscoveredResources = DiscoveredResources
  { discoveredLayout :: InstalledLayout, discoveredJava :: JavaBinding
  , frontendToolsDirs :: [FilePath], bootDocs :: [BootDoc]
  , digestRequests :: [DigestRequest], pendingChecks :: [String]
  , toolRuntimeRoots :: [FilePath], toolRuntimeSeeds :: [FilePath]
  , frontendProducerSeeds :: [FilePath] }
  deriving (Eq, Show)

-- | Pure precedence: --home, GHC_JVM_HOME, then executable prefix.
-- Caller resolves the executable's symlinks first, as the installed wrapper
-- does. Recognizes both existing bin/cmd and libexec/ghc-jvm/cmd layouts;
-- refuses arbitrary directory guessing. Empty overrides count as absent.
selectInstallHome :: DiscoveryInput -> Either ResourceRefusal FilePath
selectInstallHome input = case present (explicitHome input) of
  Just p -> path p
  Nothing -> case present (environmentHome input) of
    Just p -> path p
    Nothing ->
      let exe = callerExecutable input; dir = takeDirectory exe
      in if takeFileName dir == "bin"
         then path (takeDirectory dir)
         else if takeFileName dir == "ghc-jvm"
              && takeFileName (takeDirectory dir) == "libexec"
         then path (takeDirectory (takeDirectory dir))
         else Left (ResourceRefusal InvalidResourcePath exe
           "cannot infer install prefix: expected bin/cmd or libexec/ghc-jvm/cmd")
  where
    present (Just "") = Nothing
    present p = p
    path p | '\0' `elem` p = Left (ResourceRefusal InvalidResourcePath p "NUL in install path")
           | null p = Left (ResourceRefusal InvalidResourcePath p "empty install path")
           | otherwise = Right p

installLayout :: FilePath -> InstalledLayout
-- | Installed native finished-module envelope producer. This is the single
-- spelling of the tool path: discovery binds it into 'digestRequests'
-- and callers resolve it through their existing stage policy. Mirrors
-- the planner install location one level up.
nativeEnvelopePath :: InstalledLayout -> FilePath
nativeEnvelopePath layout = installHome layout </> "libexec/ghc-jvm/module-envelope"

-- | The actual required envelope snapshots retained at discovery: the
-- installed envelope binary plus the installer-owned record naming its
-- digest helper. Both ride in 'digestRequests' (snapshots, never
-- authenticated here) on envelope-capable installs. Callers must recheck
-- these snapshots at use (pre/post equality under existing ownership
-- assumptions); this helper returns exactly those two requests so the
-- use-site recheck covers the same snapshot set, never a substitute.
-- Absence yields an empty list; the caller then fails closed (no claim).
envelopeSnapshotRequests :: DiscoveredResources -> [DigestRequest]
envelopeSnapshotRequests resources =
  [ request
  | request <- digestRequests resources
  , digestLabel request == "native module envelope"
    || digestLabel request == "digest tool path record snapshot"
  ]

installLayout home =
  let lib = home </> "libexec/ghc-jvm"; share = home </> "share/ghc-jvm"
  in InstalledLayout home (lib </> "frontend/bin/ghc-jvm-frontend")
       (lib </> "jvm/ghc-jvm-compiler.jar") (lib </> "jvm/ghc-jvm-rts.jar")
       (lib </> "deps/bcprov-jdk18on-1.83.jar") (lib </> "jvm/ghc-jvm-validator.jar")
       (lib </> "jvm/rts")
       (lib </> "native") (lib </> "licenses") (lib </> "schemas/jstg-v2.schema.json")
       (share </> "bootlib.index.json") (lib </> "jdk-home.txt")
       (lib </> "frontend-tools-path.txt")
       (lib </> "tool-runtime-read-roots.txt") (lib </> "tool-runtime-read-seeds.txt")
       (lib </> "frontend-producer-seeds.txt")

-- | Exact installed SHA record: 64 lowercase hexadecimal digits and one LF.
-- No path, whitespace trimming, alternate spelling, or ambient lookup is
-- accepted. The executable's location is fixed by the selected install.
parsePlannerSha256 :: FilePath -> String -> Either ResourceRefusal String
parsePlannerSha256 record raw = do
  unlessE (isFixedShaRecord raw)
    MalformedResource record "planner SHA record must be exactly 64 lowercase hex digits followed by LF"
  pure (take 64 raw)

-- | Selected-prune-only IO admission of the fixed installed planner pair.
-- Ordinary discovery deliberately does not read or require either file, so
-- older and non-pruning installs retain their existing resource contract.
-- The installer owns metadata-planner.sha256; its expected SHA is compared
-- against the executable through the established raw-byte digest provider.
-- The record itself is snapshotted, not independently authenticated here.
-- Neither discovered code nor a version probe is executed by this API.
discoverPlannerResource :: Maybe DigestProvider -> DiscoveredResources
  -> IO (Either ResourceRefusal PlannerResource)
discoverPlannerResource Nothing resources = pure (Left (ResourceRefusal
  DigestUnavailable (plannerPath resources) "raw-byte SHA-256 provider is required"))
discoverPlannerResource provider resources = protect executablePath $ do
  let home = installHome (discoveredLayout resources)
  either throwIO pure (validPath home home)
  canonicalHome <- canonicalizePath home
  unless (isAbsolute home && canonicalHome == home)
    (refuse InvalidResourcePath home "planner install home must be canonical absolute")
  mapM_ requirePlannerFile [record, executablePath]
  requireExecutable executablePath
  raw <- readPlannerRecord record
  expected <- either throwIO pure (parsePlannerSha256 record raw)
  let requests =
        [ DigestRequest "native metadata planner SHA record snapshot" record Nothing
        , DigestRequest "native metadata planner" executablePath (Just expected) ]
  snapshots <- verifyResourceDigests provider (resources { digestRequests = requests })
    >>= either throwIO pure
  -- Bind the parsed record to the captured record snapshot, rather than
  -- returning a digest of different record bytes observed during hashing.
  after <- readPlannerRecord record
  unless (after == raw) (refuse DigestMismatch record "planner SHA record changed during verification")
  mapM_ requirePlannerFile [record, executablePath]
  requireExecutable executablePath
  pure (PlannerResource executablePath expected snapshots)
  where
    executablePath = plannerPath resources
    record = executablePath ++ ".sha256"

plannerPath :: DiscoveredResources -> FilePath
plannerPath resources = installHome (discoveredLayout resources)
  </> "libexec/ghc-jvm/metadata-planner"

requirePlannerFile :: FilePath -> IO ()
requirePlannerFile path = do
  requireFile path
  status <- getFileStatus path
  unless (isRegularFile status)
    (refuse MissingResource path "planner resource must be a regular file")
  canonical <- canonicalizePath path
  unless (canonical == path)
    (refuse InvalidResourcePath path "planner resource must use its canonical installed path")

readPlannerRecord :: FilePath -> IO String
readPlannerRecord path = withFile path ReadMode $ \handle -> do
  size <- hFileSize handle
  unless (size == 65) (refuse MalformedResource path "planner SHA record must be exactly 65 bytes")
  hSetEncoding handle utf8
  text <- hGetContents handle
  let bounded = take 66 text
  _ <- evaluate (length bounded)
  pure bounded

-- | Installed boot-library archive writer identity. The installer stamps
-- this version into @boot-archive-manifest.json@; reuse refuses a
-- manifest stamped otherwise. Single source so the driver's bound
-- expectation cannot drift from the retained reuse fixtures.
bootArchiveWriterVersion :: String
bootArchiveWriterVersion = "boot-archiver-1"

-- | Fixed boot-archive locations derived from the discovered layout,
-- beside the bootlib index. The manifest spelling matches
-- @BootArchiveReuse.manifestPathOf@ exactly (same directory, same
-- file name); this module keeps the one-way dependency and does not
-- import that module.
bootArchiveManifestPath :: InstalledLayout -> FilePath
bootArchiveManifestPath layout =
  takeDirectory (bootlibIndex layout) </> "boot-archive-manifest.json"

-- | Stored boot-library archive file named by the installer manifest.
bootArchiveFilePath :: InstalledLayout -> FilePath
bootArchiveFilePath layout =
  takeDirectory (bootlibIndex layout) </> "boot-archive.jar"

-- | Installer-owned record binding the stored archive bytes (SHA-256).
bootArchiveShaRecordPath :: InstalledLayout -> FilePath
bootArchiveShaRecordPath layout =
  takeDirectory (bootlibIndex layout) </> "boot-archive.jar.sha256"

-- | Installer-owned record binding the source-to-class producer
-- receipt (SHA-256) the manifest carries for the stored archive.
bootArchiveReceiptRecordPath :: InstalledLayout -> FilePath
bootArchiveReceiptRecordPath layout =
  takeDirectory (bootlibIndex layout) </> "boot-archive-producer-receipt.sha256"

-- | Exact installed boot-archive SHA record: 64 lowercase hexadecimal
-- digits and one LF. Mirrors 'parsePlannerSha256'. The label names
-- the record under test (archive SHA vs producer receipt), so each
-- refusal identifies which record malformed.
parseBootArchiveShaRecord :: String -> FilePath -> String -> Either ResourceRefusal String
parseBootArchiveShaRecord label record raw = do
  unlessE (isFixedShaRecord raw)
    MalformedResource record (label ++ " must be exactly 64 lowercase hex digits followed by LF")
  pure (take 64 raw)

-- | Fixed persisted native-validation receipt location derived from the
-- discovered layout, beside the bootlib index. The file spelling matches
-- @BootNativeReceipt.bootNativeReceiptFileName@ exactly (same directory,
-- same file name); this module keeps the one-way dependency and does not
-- import that module.
bootNativeReceiptPath :: InstalledLayout -> FilePath
bootNativeReceiptPath layout =
  takeDirectory (bootlibIndex layout) </> "boot-native-receipt.json"

-- | Installer-owned record binding the persisted native receipt bytes
-- (SHA-256). The file spelling matches
-- @BootNativeReceipt.bootNativeReceiptShaFileName@ exactly.
bootNativeReceiptShaRecordPath :: InstalledLayout -> FilePath
bootNativeReceiptShaRecordPath layout =
  takeDirectory (bootlibIndex layout) </> "boot-native-receipt.json.sha256"

-- | Exact installed native-receipt SHA record: 64 lowercase hexadecimal
-- digits and one LF, mirroring 'parseBootArchiveShaRecord'. A missing or
-- malformed record refuses REUSE (the gate falls back to a fresh full
-- validation pass), never the run.
parseBootNativeReceiptShaRecord :: FilePath -> String -> Either ResourceRefusal String
parseBootNativeReceiptShaRecord record raw =
  parseBootArchiveShaRecord "boot native receipt SHA record" record raw

-- | Installer-owned boot-library archive binding: the manifest beside
-- the index, the archive file, and the two bound SHA-256 hex digests
-- (archive bytes, source-to-class producer receipt). These are
-- snapshots only: byte verification happens at use inside reuse,
-- never in this discovery step.
data BootArchiveConfig = BootArchiveConfig
  { bootArchiveManifest :: !FilePath
  , bootArchiveFile :: !FilePath
  , bootArchiveExpectedSha256 :: !String
  , bootArchiveReceiptSha256 :: !String }
  deriving (Eq, Show)

-- | Opt-in discovery of the installer-owned boot-archive binding.
-- Ordinary discovery deliberately neither reads nor requires any of
-- these files, so older installs keep their resource contract (cf.
-- the planner precedent: 'discoverPlannerResource' stays opt-in). A
-- missing manifest is the legacy ordinary-compile leg: 'Nothing',
-- with nothing else read and no digests consulted. A present manifest
-- requires the archive SHA record, the producer receipt record (both
-- bounded 1 MiB reads parsed exactly) and the archive file itself.
-- The records are snapshotted, never authenticated here.
discoverBootArchiveConfig :: DigestProvider -> DiscoveredResources
  -> IO (Either ResourceRefusal (Maybe BootArchiveConfig))
discoverBootArchiveConfig _provider resources = protect manifest $ do
  present <- probeManifest manifest
  if not present
    then pure Nothing
    else do
      requireFile shaRecord
      shaRaw <- readRecord shaRecord
      shaHex <- either throwIO pure
        (parseBootArchiveShaRecord "boot archive SHA record" shaRecord shaRaw)
      requireFile receiptRecord
      receiptRaw <- readRecord receiptRecord
      receiptHex <- either throwIO pure
        (parseBootArchiveShaRecord "boot archive producer receipt record" receiptRecord receiptRaw)
      requireFile archive
      pure (Just (BootArchiveConfig manifest archive shaHex receiptHex))
  where
    layout = discoveredLayout resources
    manifest = bootArchiveManifestPath layout
    archive = bootArchiveFilePath layout
    shaRecord = bootArchiveShaRecordPath layout
    receiptRecord = bootArchiveReceiptRecordPath layout
    -- | Present-but-invalid manifest must refuse: only genuine ENOENT
    -- is the legacy ordinary-compile leg. A directory, a dangling
    -- symlink, or any other stat failure refuses fail-closed; the
    -- later 'requireFile' calls re-prove each binding, so a manifest
    -- swapped in after this probe still fails closed at reuse.
    probeManifest :: FilePath -> IO Bool
    probeManifest path = do
      lstatted <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
      case lstatted of
        Left err
          | isDoesNotExistError err -> pure False
          | otherwise -> refuse UnreadableResource path
              ("boot archive manifest is unreadable: " ++ show err ++ "; refusing reuse")
        Right lst
          | isDirectory lst -> refuse MalformedResource path
              "boot archive manifest path is a directory; refusing reuse"
          | otherwise -> do
              stated <- try (getFileStatus path) :: IO (Either IOException FileStatus)
              case stated of
                Left err
                  | isDoesNotExistError err -> refuse UnreadableResource path
                      ("boot archive manifest is a dangling symlink: " ++ path ++ "; refusing reuse")
                  | otherwise -> refuse UnreadableResource path
                      ("boot archive manifest is unreadable: " ++ show err ++ "; refusing reuse")
                Right _ -> pure True

-- | Pure parser of the existing schema-1 index. Relative docs are relative
-- to the index directory; absolute docs and symlinks remain accepted, as
-- in the reference. No containment/sandbox guarantee is made here.
parseBootIndex :: FilePath -> String -> Either ResourceRefusal (String, [BootDoc])
parseBootIndex index raw = do
  obj <- jsonObject index raw
  schema <- field index "schema" obj
  unlessE (schema == JNum "1") IncompatibleResource index "unknown bootlib index schema"
  profile <- field index "profile" obj >>= object index
  checkString index profile "ghc_version" "9.14"
  checkString index profile "jstg_abi" "jstg-2.2-draft"
  frontendHash <- field index "frontend_sha256" profile >>= sha index
  rows <- field index "docs" obj >>= array index
  unlessE (not (null rows)) MalformedResource index "bootlib index lists no docs"
  docs <- mapM row rows
  pure (frontendHash, docs)
  where
    row value = do
      obj <- object index value
      p <- field index "path" obj >>= string index
      validPath index p
      hash <- field index "sha256" obj >>= sha index
      pure (BootDoc (normalise (if isAbsolute p then p else takeDirectory index </> p)) hash)

-- | CONTRACT (v1): boot-closure producer/consumer separation record.
--
-- The boot docs stay exactly as produced (the index keeps the true
-- producer frontend SHA; they are never rebuilt through a branch that
-- would record the current frontend SHA over old bytes) while the
-- installed frontend is the current consumer build, which alone
-- provides source discovery for fresh compiles. This record is the
-- single explicit bridge between the two: it binds the producer index
-- bytes to the consumer frontend bytes plus the ordered doc rows, and
-- is minted only after full JSTG re-validation of every installed
-- copy. The gate keeps its exact-equality default; on a
-- producer/consumer mismatch it accepts only with a strictly validated
-- record, otherwise it refuses exactly as before. No equality is
-- weakened: every comparison below is exact, and the frontend never
-- reads boot docs (validity is re-established per compile by the
-- native boot-validation gate over snapshot bytes).
bootConsumerFileName :: String
bootConsumerFileName = "bootlib.consumer.json"

-- | Consumer record path beside the bootlib index. Same directory,
-- same file-name derivation as the boot-archive paths above.
bootConsumerRecordPath :: InstalledLayout -> FilePath
bootConsumerRecordPath layout =
  takeDirectory (bootlibIndex layout) </> bootConsumerFileName

-- | Mismatch routing signal: the discovery-time digest set names the
-- companion record snapshot iff discovery accepted a
-- producer/consumer bridge. This is routing only, never validation:
-- 'True' means every use path must verify exact
-- producer/consumer/index/document bindings plus appropriate
-- independent validation, or fail closed. The record's own
-- validation claim is never proof.
hasBootConsumerBridge :: DiscoveredResources -> Bool
hasBootConsumerBridge resources =
  any ((== "bootlib consumer record snapshot") . digestLabel) (digestRequests resources)

data BootConsumerRecord = BootConsumerRecord
  { consumerProducerFrontend :: String
  , consumerProducerIndex :: String
  , consumerFrontend :: String
  , consumerDocs :: [(String, String)] }
  deriving (Eq, Show)

parseBootConsumerRecord :: FilePath -> String -> Either ResourceRefusal BootConsumerRecord
parseBootConsumerRecord record raw = do
  obj <- jsonObject record raw
  unlessE (dedupSorted (map fst obj) == ["consumer","docs","producer","profile","schema","validation"])
    MalformedResource record "unknown boot consumer record shape"
  schema <- field record "schema" obj
  unlessE (schema == JNum "1") IncompatibleResource record "unknown boot consumer record schema"
  producer <- field record "producer" obj >>= object record
  producerFront <- field record "frontend_sha256" producer >>= sha record
  producerIndex <- field record "index_sha256" producer >>= sha record
  consumer <- field record "consumer" obj >>= object record
  consumerFront <- field record "frontend_sha256" consumer >>= sha record
  profile <- field record "profile" obj >>= object record
  checkString record profile "ghc_version" "9.14"
  checkString record profile "jstg_abi" "jstg-2.2-draft"
  rows <- field record "docs" obj >>= array record
  unlessE (not (null rows)) MalformedResource record "boot consumer record lists no docs"
  docs <- mapM docRow rows
  validation <- field record "validation" obj >>= object record
  tool <- field record "tool" validation >>= string record
  unlessE (tool == "jstg2") MalformedResource record "boot consumer record validation tool must be jstg2"
  result <- field record "result" validation >>= string record
  unlessE (result == "accepted") MalformedResource record "boot consumer record is not a fully validated acceptance"
  count <- field record "docs_validated" validation
  unlessE (count == JNum (show (length docs))) MalformedResource record "boot consumer record docs_validated does not match docs"
  pure (BootConsumerRecord producerFront producerIndex consumerFront docs)
  where
    docRow value = do
      row <- object record value
      p <- field record "path" row >>= string record
      validPath record p
      hash <- field record "sha256" row >>= sha record
      pure (p, hash)

-- | Discovery-side producer agreement: the record's producer claim
-- must match the accepted index frontend, and the record's ordered
-- doc rows must reconstruct exactly the accepted index docs (relative
-- rows resolve against the index directory, identically to the index
-- parser, so a relocated install still matches). Exact equality only.
-- Necessary but never sufficient: discovery acceptance here is NOT
-- use authorization. Every use still requires gate authorization
-- ('authorizeBootConsumer' over live index/consumer bindings) plus
-- appropriate independent validation; the record's own validation
-- claim is never proof.
checkBootConsumerProducer :: BootConsumerRecord -> FilePath -> String -> [BootDoc] -> Either ResourceRefusal ()
checkBootConsumerProducer parsed indexDir indexFront indexDocs = do
  let record = indexDir </> bootConsumerFileName
  unlessE (consumerProducerFrontend parsed == indexFront)
    IncompatibleResource record "boot consumer record producer frontend does not match the accepted index"
  let want = [BootDoc (normalise (if isAbsolute p then p else indexDir </> p)) hash
             | (p, hash) <- consumerDocs parsed]
  unlessE (want == indexDocs)
    IncompatibleResource record "boot consumer record docs do not match the accepted index in order"

-- | Gate-side consumer authorization: the discovery-side producer
-- agreement plus the live bindings the snapshot phase establishes --
-- the record's producer index SHA against the snapshotted index bytes
-- and the record's consumer frontend SHA against the verified frontend
-- snapshot. Exact equality only; anything else refuses. Authorization
-- is still not validation: the caller must additionally run
-- independent validation over the bound bytes (native gate or
-- supervised Java validator); the record's validation claim is never
-- proof.
authorizeBootConsumer :: BootConsumerRecord -> FilePath -> String -> String -> String -> [BootDoc] -> Either ResourceRefusal ()
authorizeBootConsumer parsed indexDir indexSha parsedFront verifiedFront docs = do
  let record = indexDir </> bootConsumerFileName
  checkBootConsumerProducer parsed indexDir parsedFront docs
  unlessE (consumerProducerIndex parsed == indexSha)
    IncompatibleResource record "boot consumer record producer index does not match the snapshotted index bytes"
  unlessE (consumerFrontend parsed == verifiedFront)
    IncompatibleResource record "boot consumer record consumer frontend does not match the verified frontend snapshot"

parseFrontendTools :: FilePath -> String -> Either ResourceRefusal [FilePath]
parseFrontendTools record raw = do
  -- Unlike filepath's splitSearchPath, the reference discards empty fields
  -- instead of interpreting them as the current directory.
  let dirs = filter (not . null) (splitRecord (strip raw))
  unlessE (not (null dirs)) MalformedResource record "frontend tools record is empty"
  mapM_ (validPath record) dirs
  unlessE (all isAbsolute dirs) MalformedResource record "frontend tools record has a non-absolute entry"
  unlessE (all (not . any (`elem` "\r\n")) dirs) MalformedResource record "frontend tools record must be one line"
  pure dirs
  where
    splitRecord text = case break (== searchPathSeparator) text of
      (part, []) -> [part]
      (part, _:rest) -> part : splitRecord rest

-- | CONTRACT (v2): install-bound tool runtime read-roots.
--
-- A missing transitive Nix runtime closure (observed: coreutils'
-- @sha256sum@ dying when dyld could not read @libgmp@ inside the
-- stage sandbox) is a product sandbox scoping defect, not a
-- loader bug. The install step records the finite transitive
-- closures of the DECLARED stage tools (pinned hasher, pinned
-- JDK java, top-level executables of each frontend-tools dir)
-- via a read-only offline @nix path-info --recursive@ query into
-- @tool-runtime-read-roots.txt@ (one canonical absolute
-- @\/nix\/store\/@ root per line). The installer queries the
-- TOP-LEVEL store roots derived from the declared executables
-- (@\/nix\/store\/\<name\>@ prefixes); subpath query operands
-- are NOT relied on. The exact queried roots are recorded into
-- @tool-runtime-read-seeds.txt@ (same line format, the actual
-- query argv), so the seeds file documents WHAT was queried.
-- Executable provenance stays in the already digest-bound
-- @sha256sum-path.txt@, @jdk-home.txt@ and
-- @frontend-tools-path.txt@ records, which the installer reads.
-- Bounds (reader-enforced): file <= 1 MiB, <= 4096 lines, each
-- line <= 512 bytes, no empty lines, no whitespace of any kind
-- (space, tab, CR and Unicode spaces are rejected BEFORE any
-- trimming -- nothing is stripped), ASCII-only store charset,
-- absolute, normalised, inside @\/nix\/store\/@ with an exact
-- 32-character nix-base32 hash, a dash, and a nonempty name.
-- Duplicate entries are rejected explicitly. Discovery requires
-- both records, validates both with this same parser,
-- existence-checks every root (file or directory), requires
-- every seed to appear verbatim in the roots
-- ('seedRootsCoveredBy': the recorded closure must contain its
-- own query inputs), and digest-binds both files; the stage
-- policy appends ONLY the roots to the read-only tool set --
-- never anything derived from the seeds alone. PATH, allowed
-- executables, writable roots, and network stay unchanged, and
-- there is deliberately no blanket @\/nix\/store@ grant.
parseToolRuntimeRoots :: FilePath -> String -> Either ResourceRefusal [FilePath]
parseToolRuntimeRoots record raw = do
  unlessE (length raw <= 1048576) MalformedResource record "tool runtime record exceeds 1 MiB"
  unlessE (not (null raw)) MalformedResource record "tool runtime record is empty"
  let roots = lines raw
  unlessE (length roots <= 4096) MalformedResource record "tool runtime record lists too many roots"
  mapM_ check roots
  unlessE (hasNoDups roots) MalformedResource record "tool runtime record lists duplicate entries"
  pure roots
  where
    check root = do
      unlessE (not (null root)) MalformedResource record "tool runtime record has a blank line"
      validPath record root
      unlessE (length root <= 512) MalformedResource record "tool runtime record entry is overlong"
      unlessE (all (not . isSpace) root) MalformedResource record "tool runtime record entry contains whitespace"
      unlessE (isAbsolute root && normalise root == root) MalformedResource record "tool runtime record entry must be canonical absolute"
      case stripPrefix "/nix/store/" root of
        Nothing -> Left (ResourceRefusal MalformedResource record "tool runtime record entry is outside the Nix store")
        Just name ->
          unlessE (validStoreName name)
            MalformedResource record "tool runtime record entry is not a valid store name"
    -- | Exact Nix store name: 32 nix-base32 hash chars, a dash,
    -- then a nonempty ASCII name. 'isAlphaNum' is deliberately
    -- NOT used: it accepts Unicode. The nix base32 alphabet omits
    -- e, o, t and u.
    validStoreName name = case splitAt 32 name of
      (hash, '-':rest) -> length hash == 32 && all (`elem` nix32chars) hash
        && not (null rest) && all isStoreChar rest
      _ -> False
    nix32chars = "0123456789abcdfghijklmnpqrsvwxyz"
    isStoreChar c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
      || ('0' <= c && c <= '9') || c `elem` "+-_.?="

-- | Pure consistency check: every recorded query seed must appear
-- verbatim in the recorded closure output. A swapped or truncated
-- roots file that drops a queried seed is refused even when every
-- listed root is individually valid and present.
-- B3: merge-join over two sorted passes instead of the old per-seed
-- 'elem' rescan of the roots list; meaning is identical.
seedRootsCoveredBy :: [FilePath] -> [FilePath] -> Bool
seedRootsCoveredBy = subsetSorted

-- | CONTRACT (v1): frontend SHA-bound finite producer runtime seed record.
--
-- A permission denial on the oracle's @lib/settings@ inside the stage
-- sandbox (the frontend binary bakes the oracle store path at Nix build
-- time) is a product sandbox scoping defect: the install query seeded
-- only the hasher, JDK java, and frontend-tools executables, never the
-- frontend producer's own store routes, while the granted stage profile
-- covers only the installed frontend copy. The prepare step therefore
-- emits @frontend-producer-seeds.txt@ binding the installed frontend
-- binary (SHA-256) to its producer store roots (the Nix-built frontend
-- output root plus the oracle root from accepted hash-bound build
-- provenance); the install step carries it into the prefix; the
-- install query includes its seeds; discovery binds the record and
-- requires its seeds in the recorded query seeds AND roots.
-- Grammar (strict, mirrors the v2 root entry grammar; nothing is
-- stripped): line 1 is exactly @frontend \<64 lowercase hex\>@ naming
-- the installed frontend binary this record was emitted for; lines 2..n
-- are top-level @\/nix\/store\/@ roots in the exact
-- 'parseToolRuntimeRoots' entry format. Bounds (reader-enforced): file
-- <= 64 KiB, exactly one @frontend@ line plus 1..64 root lines, each
-- line <= 512 bytes, no blanks, ASCII-only, canonical store names,
-- duplicates rejected (inherited). The roots are query seeds only;
-- PATH, allowed executables, writable roots, and network stay
-- unchanged, and no ambient GHC, store blanket grant, binary string
-- scan, or hardcoded product path is ever consulted. A missing,
-- invalid, or stale record (SHA mismatch against the accepted index
-- frontend hash) refuses fail-closed here; the binary itself stays
-- digest-bound through the existing @"frontend"@ request.
data FrontendProducerSeeds = FrontendProducerSeeds
  { producerFrontendSha256 :: String, producerSeedRoots :: [FilePath] }
  deriving (Eq, Show)

parseFrontendProducerSeeds :: FilePath -> String -> Either ResourceRefusal FrontendProducerSeeds
parseFrontendProducerSeeds record raw = do
  unlessE (length raw <= 65536) MalformedResource record "frontend producer record exceeds 64 KiB"
  unlessE (not (null raw)) MalformedResource record "frontend producer record is empty"
  case lines raw of
    [] -> Left (ResourceRefusal MalformedResource record "frontend producer record is empty")
    (first : rest) -> do
      shaHex <- case stripPrefix "frontend " first of
        Just hex | isSha hex -> pure hex
        _ -> Left (ResourceRefusal MalformedResource record "frontend producer record first line must be 'frontend <64 lowercase hex>'")
      roots <- parseToolRuntimeRoots record (unlines rest)
      unlessE (not (null roots) && length roots <= 64) MalformedResource record "frontend producer record lists an out-of-bounds seed root count (want 1..64)"
      pure (FrontendProducerSeeds shaHex roots)

-- | CONTRACT (v1): envelope SHA-bound finite producer runtime seed record.
--
-- The installed envelope tool is built outside the Nix frontend
-- closure (the pinned build-GHC invocation in the installer), so its
-- runtime closure is not covered by the frontend producer seeds.
-- The install step therefore emits @envelope-producer-seeds.txt@
-- binding the installed envelope binary (SHA-256) to its actual
-- build provenance: the top-level store root of the pinned build
-- GHC that compiled the installed binary (overridable only by an
-- explicit accepted root, never guessed); the install query includes
-- its seeds exactly like the frontend producer seeds. The frontend
-- record stays frontend-only: envelope roots are never appended to
-- it. Grammar (strict, mirrors the v1 frontend record and the v2
-- root entry grammar; nothing is stripped): line 1 is exactly
-- @envelope \<64 lowercase hex\>@ naming the installed envelope
-- binary this record was emitted for; lines 2..n are top-level
-- @\/nix\/store\/@ roots in the exact 'parseToolRuntimeRoots' entry
-- format. Bounds (reader-enforced): file <= 64 KiB, exactly one
-- @envelope@ line plus 1..64 root lines, each line <= 512 bytes, no
-- blanks, ASCII-only, canonical store names, duplicates rejected
-- (inherited). The roots are query seeds only; PATH, allowed
-- executables, writable roots, and network stay unchanged, and no
-- ambient GHC, store blanket grant, binary string scan, or hardcoded
-- product path is ever consulted. On envelope-capable installs
-- (envelope binary present) a missing, invalid, or
-- non-covering record refuses fail-closed here; the record SHA
-- becomes the expected digest of the installed envelope binary
-- (enforced through the existing digest verification, never here),
-- while the binary itself was already digest-bound as a snapshot.
data EnvelopeProducerSeeds = EnvelopeProducerSeeds
  { envelopeProducerSha256 :: String, envelopeSeedRoots :: [FilePath] }
  deriving (Eq, Show)

parseEnvelopeProducerSeeds :: FilePath -> String -> Either ResourceRefusal EnvelopeProducerSeeds
parseEnvelopeProducerSeeds record raw = do
  unlessE (length raw <= 65536) MalformedResource record "envelope producer record exceeds 64 KiB"
  unlessE (not (null raw)) MalformedResource record "envelope producer record is empty"
  case lines raw of
    [] -> Left (ResourceRefusal MalformedResource record "envelope producer record is empty")
    (first : rest) -> do
      shaHex <- case stripPrefix "envelope " first of
        Just hex | isSha hex -> pure hex
        _ -> Left (ResourceRefusal MalformedResource record "envelope producer record first line must be 'envelope <64 lowercase hex>'")
      roots <- parseToolRuntimeRoots record (unlines rest)
      unlessE (not (null roots) && length roots <= 64) MalformedResource record "envelope producer record lists an out-of-bounds seed root count (want 1..64)"
      pure (EnvelopeProducerSeeds shaHex roots)

-- | Boot receipt obligation text: discovery emits it (no receipt exists at
-- discovery time); the automatic native gate path discharges it after a
-- fresh validated pass via 'noteBootValidation'. Single source so the
-- emitted and discharged obligations cannot drift.
bootValidationObligation :: String
bootValidationObligation = "Boot-library JSTG semantic validation/reuse receipt is not established"

-- | Discharge the boot receipt obligation after the automatic native gate
-- establishes its fresh validated receipt. Exact-text removal only: any
-- other obligation is untouched, and an already-discharged value returns
-- unchanged (never an error, never a duplicate).
noteBootValidation :: DiscoveredResources -> DiscoveredResources
noteBootValidation resources =
  resources { pendingChecks = filter (/= bootValidationObligation) (pendingChecks resources) }

-- | Opt-in discovery of the installer-owned producer/consumer bridge
-- record beside the bootlib index (cf. the archive precedent:
-- 'discoverBootArchiveConfig' stays opt-in). A missing record is the
-- legacy single-frontend leg: 'Nothing', with nothing else read.
-- A present record is strictly parsed and must agree with the
-- accepted index (producer claim plus ordered docs, exact equality);
-- present-but-invalid or disagreeing records refuse fail-closed.
-- Only genuine ENOENT is the legacy leg: a directory, a dangling
-- symlink, or any other stat failure refuses. Discovery acceptance
-- is routing only, never use authorization: the record's validation
-- claim is never proof, and every use path with a present record
-- must still verify exact index/consumer bindings plus independent
-- validation, or fail closed.
discoverBootConsumer :: FilePath -> String -> [BootDoc] -> IO (Maybe BootConsumerRecord)
discoverBootConsumer index frontHash docs = do
  let record = takeDirectory index </> bootConsumerFileName
  present <- probeConsumer record
  if not present
    then pure Nothing
    else do
      requireFile record
      raw <- readRecord record
      parsed <- either throwIO pure (parseBootConsumerRecord record raw)
      either throwIO pure (checkBootConsumerProducer parsed (takeDirectory index) frontHash docs)
      pure (Just parsed)
  where
    probeConsumer path = do
      lstatted <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
      case lstatted of
        Left err
          | isDoesNotExistError err -> pure False
          | otherwise -> refuse UnreadableResource path
              ("boot consumer record is unreadable: " ++ show err ++ "; refusing")
        Right lst
          | isDirectory lst -> refuse MalformedResource path
              "boot consumer record path is a directory; refusing"
          | otherwise -> do
              stated <- try (getFileStatus path) :: IO (Either IOException FileStatus)
              case stated of
                Left err
                  | isDoesNotExistError err -> refuse UnreadableResource path
                      ("boot consumer record is a dangling symlink: " ++ path ++ "; refusing")
                  | otherwise -> refuse UnreadableResource path
                      ("boot consumer record is unreadable: " ++ show err ++ "; refusing")
                Right _ -> pure True

-- | Environment lookup and executable discovery; no PATH tool lookup or
-- execution. An explicit/home override never falls back to a different tree.
discoverInstalledResources :: Maybe FilePath -> IO (Either ResourceRefusal DiscoveredResources)
discoverInstalledResources home = protect "environment/executable" $ do
  envHome <- lookupEnv "GHC_JVM_HOME"
  envJava <- lookupEnv "JAVA_HOME"
  exe <- getExecutablePath
  discover (DiscoveryInput home envHome envJava exe)

-- | Deterministic test/composition seam. Relative overrides resolve against
-- cwd. Prefix and executable symlinks are followed; required asset symlinks
-- are accepted if their targets have the required file/directory kind.
discoverInstalledResourcesAt :: DiscoveryInput -> IO (Either ResourceRefusal DiscoveredResources)
discoverInstalledResourcesAt input = protect (callerExecutable input) (discover input)

discover :: DiscoveryInput -> IO DiscoveredResources
discover input = do
  -- Resolving an executable is unnecessary when an override owns selection.
  resolved <- if any nonempty [explicitHome input, environmentHome input]
    then pure input
    else do
      either throwIO pure (validPath (callerExecutable input) (callerExecutable input))
      exe <- canonicalizePath =<< makeAbsolute (callerExecutable input)
      pure input { callerExecutable = exe }
  home <- either throwIO pure (selectInstallHome resolved)
  absolute <- canonicalizePath =<< makeAbsolute home
  let layout = installLayout absolute
      files = [frontendExe layout, compilerJar layout, rtsJar layout, bcprovJar layout
              , validatorJar layout
              , validatorSchema layout, bootlibIndex layout, jdkRecord layout, frontendToolsRecord layout
              , toolRuntimeRootsRecord layout, toolRuntimeSeedsRecord layout
              , frontendProducerSeedsRecord layout]
  mapM_ requireFile files
  mapM_ requireDir [rtsClasses layout, nativeDir layout, licensesDir layout]
  requireExecutable (frontendExe layout)
  toolsRaw <- readRecord (frontendToolsRecord layout)
  dirs <- either throwIO pure (parseFrontendTools (frontendToolsRecord layout) toolsRaw)
  mapM_ requireDir dirs
  rootsRaw <- readRecord (toolRuntimeRootsRecord layout)
  roots <- either throwIO pure (parseToolRuntimeRoots (toolRuntimeRootsRecord layout) rootsRaw)
  mapM_ requireAnyExist roots
  seedsRaw <- readRecord (toolRuntimeSeedsRecord layout)
  seeds <- either throwIO pure (parseToolRuntimeRoots (toolRuntimeSeedsRecord layout) seedsRaw)
  -- The seeds file records the exact queried top-level roots, in the
  -- same line format. The recorded closure must contain its own
  -- query inputs; a roots file swapped for an unrelated closure is
  -- refused here even when every listed root is individually valid.
  unless (seedRootsCoveredBy seeds roots)
    (refuse MalformedResource (toolRuntimeRootsRecord layout)
      "tool runtime seeds are not covered by the recorded roots")
  producerRaw <- readRecord (frontendProducerSeedsRecord layout)
  producer <- either throwIO pure (parseFrontendProducerSeeds (frontendProducerSeedsRecord layout) producerRaw)
  jdk <- readRecord (jdkRecord layout)
  java <- case firstNonempty (environmentJavaHome input) of
    Just p -> AmbientJava <$> javaPath (jdkRecord layout) p
    Nothing | null (strip jdk) -> pure SearchPathJava
            | otherwise -> RecordedJava <$> javaPath (jdkRecord layout) (strip jdk)
  index <- readRecord (bootlibIndex layout)
  (frontHash, docs) <- either throwIO pure (parseBootIndex (bootlibIndex layout) index)
  -- Opt-in producer/consumer bridge (see the v1 CONTRACT above): when
  -- the companion record is present it must agree with the accepted
  -- index (producer claim plus ordered docs, exact equality), and the
  -- frontend bindings below follow the record's consumer frontend
  -- instead of the index producer frontend. Absence keeps the legacy
  -- single-frontend contract byte-for-byte: the producer record and
  -- the frontend digest stay bound to the accepted index frontend.
  mConsumer <- discoverBootConsumer (bootlibIndex layout) frontHash docs
  let frontendExpected = maybe frontHash consumerFrontend mConsumer
  -- The producer record is bound to the accepted frontend identity: a
  -- record emitted for a different frontend binary (stale copy, swapped
  -- install) refuses here even when its roots are individually valid.
  -- The installed binary itself stays digest-bound through the
  -- existing "frontend" request below.
  unless (producerFrontendSha256 producer == frontendExpected)
    (refuse MalformedResource (frontendProducerSeedsRecord layout)
      (case mConsumer of
        Nothing -> "frontend producer record is stale: frontend SHA does not match the accepted index"
        Just _ -> "frontend producer record is stale: frontend SHA does not match the accepted consumer frontend"))
  -- The producer seeds must have been part of the recorded install
  -- query AND its published closure; a query run that omitted them
  -- (or a swapped roots file that dropped them) refuses here.
  unless (seedRootsCoveredBy (producerSeedRoots producer) seeds)
    (refuse MalformedResource (frontendProducerSeedsRecord layout)
      "frontend producer seeds are missing from the recorded query seeds")
  unless (seedRootsCoveredBy (producerSeedRoots producer) roots)
    (refuse MalformedResource (frontendProducerSeedsRecord layout)
      "frontend producer seeds are not covered by the recorded roots")
  mapM_ (requireFile . bootPath) docs
  schema <- readRecord (validatorSchema layout)
  _ <- either throwIO pure (jsonObject (validatorSchema layout) schema)
  assets <- readNativeAssets (nativeDir layout </> "native.json")
  -- Native-producer execution bindings: the installed envelope tool
  -- binary plus the installer-owned record naming its digest helper.
  -- Tool identity is not just the helper SHA: the envelope run reads
  -- the tool binary, spawns the declared helper, and needs the
  -- recorded runtime closure (already snapshot-bound above through
  -- the tool runtime roots/seeds records, whose seeds include the
  -- pinned helper). Recorded only when present so older installs
  -- keep their discovery contract (cf. the planner precedent:
  -- 'discoverPlannerResource' stays opt-in); absence is a pending
  -- obligation, and any build fails closed at the envelope attempt.
  -- On envelope-capable installs the installer-owned SHA-bound
  -- envelope producer record (see the v1 CONTRACT) attests the
  -- binary: the record SHA becomes the expected digest of the
  -- envelope binary request below, so digest verification
  -- authenticates the binary instead of merely snapshotting it. The
  -- record itself is snapshotted, never independently authenticated
  -- here -- the caller rechecks the snapshots at use.
  let envelopeBin = nativeEnvelopePath layout
      shaRecord = installHome layout </> "libexec/ghc-jvm/sha256sum-path.txt"
      envelopeSeedsRecord =
        installHome layout </> "libexec/ghc-jvm/envelope-producer-seeds.txt"
  envelopePresent <- doesFileExist envelopeBin
  shaPresent <- doesFileExist shaRecord
  when envelopePresent (requireFile envelopeBin)
  when shaPresent (requireFile shaRecord)
  -- Envelope-capable installs carry the SHA-bound producer record
  -- for the envelope binary: it is required, strictly validated,
  -- and its seeds must have been part of the recorded install query
  -- AND its published closure -- the same seed/query/closure
  -- membership the frontend producer record carries. Older installs
  -- without the envelope binary keep their discovery contract
  -- untouched (no record required, no request added).
  envelopeSeeds <- if not envelopePresent
    then pure Nothing
    else do
      requireFile envelopeSeedsRecord
      envelopeRaw <- readRecord envelopeSeedsRecord
      parsed <- either throwIO pure
        (parseEnvelopeProducerSeeds envelopeSeedsRecord envelopeRaw)
      unless (seedRootsCoveredBy (envelopeSeedRoots parsed) seeds)
        (refuse MalformedResource envelopeSeedsRecord
          "envelope producer seeds are missing from the recorded query seeds")
      unless (seedRootsCoveredBy (envelopeSeedRoots parsed) roots)
        (refuse MalformedResource envelopeSeedsRecord
          "envelope producer seeds are not covered by the recorded roots")
      pure (Just parsed)
  let envelopeExpected = fmap envelopeProducerSha256 envelopeSeeds
      consumerPath = bootConsumerRecordPath layout
      requests =
        [ DigestRequest "frontend" (frontendExe layout) (Just frontendExpected)
        , DigestRequest "validator schema" (validatorSchema layout) (Just schemaSha256)
        , DigestRequest "compiler.jar snapshot" (compilerJar layout) Nothing
        , DigestRequest "rts.jar snapshot" (rtsJar layout) Nothing
        , DigestRequest "bcprov.jar snapshot" (bcprovJar layout) Nothing
        , DigestRequest "validator.jar snapshot" (validatorJar layout) Nothing
        , DigestRequest "bootlib index snapshot" (bootlibIndex layout) Nothing ]
        ++ [DigestRequest "metadata snapshot" p Nothing | p <-
             [jdkRecord layout, frontendToolsRecord layout, nativeDir layout </> "native.json"]]
        ++ [DigestRequest "tool runtime roots snapshot" (toolRuntimeRootsRecord layout) Nothing
           ,DigestRequest "tool runtime seeds snapshot" (toolRuntimeSeedsRecord layout) Nothing
           ,DigestRequest "frontend producer seeds snapshot" (frontendProducerSeedsRecord layout) Nothing ]
        ++ [DigestRequest "bootlib consumer record snapshot" consumerPath Nothing | mConsumer /= Nothing]
        ++ [DigestRequest "native module envelope" envelopeBin envelopeExpected | envelopePresent]
        ++ [DigestRequest "envelope producer seeds snapshot" envelopeSeedsRecord Nothing | envelopePresent]
        ++ [DigestRequest "digest tool path record snapshot" shaRecord Nothing | shaPresent]
        ++ [DigestRequest "bootlib doc" (bootPath d) (Just (bootSha256 d)) | d <- docs]
        ++ assets
      obligations =
        [ "All digestRequests require a caller-supplied raw-byte SHA-256 provider"
        , "Selected Java requires a successful exact-major-25 executable probe"
        , "Compiler/RTS jar ABI, native assets and license contents require production validation"
        , bootValidationObligation ]
        ++ ["native module envelope absent; native finished-module claim unavailable" | not envelopePresent]
        ++ ["digest tool path record absent; native envelope digest child unbound" | not shaPresent]
  pure (DiscoveredResources layout java dirs docs requests obligations
    roots seeds (producerSeedRoots producer))
  where
    nonempty = maybe False (not . null)
    firstNonempty (Just "") = Nothing
    firstNonempty p = p
    javaPath record p = do
      either throwIO pure (validPath record p)
      when (any (`elem` "\r\n") p) (refuse MalformedResource record "JDK home must be one line")
      -- Relative JAVA_HOME/record values retain reference cwd-relative semantics.
      exe <- makeAbsolute (p </> "bin/java")
      requireFile exe
      requireExecutable exe
      pure exe

readNativeAssets :: FilePath -> IO [DigestRequest]
readNativeAssets manifest = do
  requireFile manifest
  raw <- readRecord manifest
  obj <- either throwIO pure (jsonObject manifest raw)
  schema <- either throwIO pure (field manifest "schema" obj)
  unless (schema == JNum "1") (refuse IncompatibleResource manifest "unknown native asset schema")
  rows <- either throwIO pure (field manifest "assets" obj >>= array manifest)
  forM rows $ \value -> do
    row <- either throwIO pure (object manifest value)
    rel <- either throwIO pure (field manifest "path" row >>= string manifest)
    either throwIO pure (validPath manifest rel)
    hash <- either throwIO pure (field manifest "sha256" row >>= sha manifest)
    let p = if isAbsolute rel then rel else takeDirectory manifest </> rel
    requireFile p
    pure (DigestRequest "native asset (not loaded)" p (Just hash))

-- | Explicit integrity stage. No provider is a structured refusal. Provider
-- output must be lowercase SHA-256 hex; expected bindings must match. Tools
-- without an expected digest are ONLY snapshotted, never authenticated.
verifyResourceDigests :: Maybe DigestProvider -> DiscoveredResources
  -> IO (Either ResourceRefusal [DigestSnapshot])
verifyResourceDigests Nothing resources = pure (Left (ResourceRefusal DigestUnavailable
  (installHome (discoveredLayout resources)) "raw-byte SHA-256 provider is required"))
verifyResourceDigests (Just provider) resources = protect "digest provider" $
  forM (digestRequests resources) $ \request -> do
    got <- provider (digestPath request) >>= either
      (refuse DigestUnavailable (digestPath request)) pure
    unless (isSha got) (refuse MalformedResource (digestPath request) "provider returned malformed SHA-256")
    case expectedSha256 request of
      Just want | want /= got -> refuse DigestMismatch (digestPath request)
        (digestLabel request ++ " changed; refusing substitution")
      _ -> pure (DigestSnapshot request got)

protect :: FilePath -> IO a -> IO (Either ResourceRefusal a)
protect p action = do
  outer <- try (try action) -- Catch IO errors, never async exceptions.
  pure $ case outer of
    Left err -> Left (ResourceRefusal UnreadableResource p (show (err :: IOException)))
    Right inner -> inner

refuse :: RefusalCode -> FilePath -> String -> IO a
refuse code p detail = throwIO (ResourceRefusal code p detail)

requireFile :: FilePath -> IO ()
requireFile p = do
  either throwIO pure (validPath p p)
  ok <- doesFileExist p
  unless ok (refuse MissingResource p "required regular file is missing or has wrong kind")
  perms <- getPermissions p
  unless (readable perms) (refuse UnreadableResource p "required file is unreadable")

requireDir :: FilePath -> IO ()
requireDir p = do
  ok <- doesDirectoryExist p
  unless ok (refuse MissingResource p "required directory is missing or has wrong kind")

requireExecutable :: FilePath -> IO ()
requireExecutable p = do
  -- Inspect declared mode, not access(X_OK): a deny-exec qualification sandbox
  -- intentionally forbids running discovered tools. Actual runnability is a
  -- separate caller probe; this slice must never execute a discovered tool.
  mode <- fileMode <$> getFileStatus p
  let executeBits = ownerExecuteMode .|. groupExecuteMode .|. otherExecuteMode
  unless (mode .&. executeBits /= 0) (refuse UnreadableResource p "required file has no execute mode bits")

-- | A closure root may be a directory or a plain file; either kind
-- is a legitimate read grant, but a missing path refuses.
requireAnyExist :: FilePath -> IO ()
requireAnyExist p = do
  either throwIO pure (validPath p p)
  file <- doesFileExist p
  dir <- doesDirectoryExist p
  unless (file || dir) (refuse MissingResource p "required runtime root is missing")

readRecord :: FilePath -> IO String
readRecord p = withFile p ReadMode $ \h -> do
  size <- hFileSize h
  when (size > 1048576) (refuse MalformedResource p "metadata record exceeds 1 MiB")
  hSetEncoding h utf8
  text <- hGetContents h
  _ <- evaluate (length text)
  pure text

strip :: String -> String
strip = reverse . dropWhile isSpace . reverse . dropWhile isSpace

validPath :: FilePath -> FilePath -> Either ResourceRefusal ()
validPath record p = unlessE (not (null p) && '\0' `notElem` p)
  InvalidResourcePath record "empty path or NUL in resource path"

unlessE :: Bool -> RefusalCode -> FilePath -> String -> Either ResourceRefusal ()
unlessE True _ _ _ = Right ()
unlessE False code p detail = Left (ResourceRefusal code p detail)

jsonObject :: FilePath -> String -> Either ResourceRefusal [(String, JVal)]
jsonObject p raw = do
  -- Jstg.Json intentionally leaves policy to consumers. Bound nesting before
  -- parsing, and reject raw controls in strings (its parser accepts them).
  preflight 0 False False raw
  value <- case parseJson raw of
    Left err -> Left (ResourceRefusal MalformedResource p err)
    Right result -> Right result
  checkTree value
  object p value
  where
    preflight :: Int -> Bool -> Bool -> String -> Either ResourceRefusal ()
    preflight _ _ _ [] = Right ()
    preflight depth quoted escaped (c:cs)
      | quoted && ord c < 32 = Left (ResourceRefusal MalformedResource p "raw control in JSON string")
      | escaped = preflight depth quoted False cs
      | quoted && c == '\\' = preflight depth True True cs
      | c == '"' = preflight depth (not quoted) False cs
      | quoted = preflight depth True False cs
      | c `elem` "[{" = do
          unlessE (depth < 128) MalformedResource p "JSON nesting exceeds 128"
          preflight (depth + 1) False False cs
      | c `elem` "]}" = preflight (depth - 1) False False cs
      | otherwise = preflight depth False False cs
    checkTree (JObj obj) = object p (JObj obj) >> mapM_ (checkTree . snd) obj
    checkTree (JArr rows) = mapM_ checkTree rows
    checkTree (JNum text) = unlessE (all (`elem` "0123456789eE+.-") text
      && not ("--" `contains` text)) MalformedResource p "malformed JSON number"
    checkTree _ = Right ()
    contains = isInfixOf

object :: FilePath -> JVal -> Either ResourceRefusal [(String, JVal)]
object p (JObj obj) = do
  unlessE (hasNoDups (map fst obj)) MalformedResource p "duplicate JSON object key"
  pure obj
object p _ = Left (ResourceRefusal MalformedResource p "expected JSON object")

array :: FilePath -> JVal -> Either ResourceRefusal [JVal]
array _ (JArr rows) = Right rows
array p _ = Left (ResourceRefusal MalformedResource p "expected JSON array")

field :: FilePath -> String -> [(String, JVal)] -> Either ResourceRefusal JVal
field p key obj = maybe (Left (ResourceRefusal MalformedResource p ("missing field: " ++ key))) Right (lookup key obj)

string :: FilePath -> JVal -> Either ResourceRefusal String
string _ (JStr text) = Right text
string p _ = Left (ResourceRefusal MalformedResource p "expected JSON string")

isSha :: String -> Bool
isSha text = length text == 64 && all (`elem` "0123456789abcdef") text

sha :: FilePath -> JVal -> Either ResourceRefusal String
sha p value = do
  text <- string p value
  unlessE (isSha text) MalformedResource p "expected 64 lowercase SHA-256 hex digits"
  pure text

checkString :: FilePath -> [(String, JVal)] -> String -> String -> Either ResourceRefusal ()
checkString p obj key want = do
  got <- field p key obj >>= string p
  unlessE (got == want) IncompatibleResource p (key ++ ": expected " ++ want ++ ", got " ++ got)

-- | CONTRACT (v1, FUTURE ROUTE, NOT WIRED): frontend finite projected
-- relocation seed record. NO EQUIVALENCE CLAIMED.
--
-- The pinned stage2 settings use @$topdir@ plus a relative package DB,
-- but all 54 pinned @.conf@ files carry absolute @\/nix\/store@ import
-- dirs into @stage2\/store@ (the relocation blocker). The future route
-- would copy the closure to a projection root, apply a deterministic
-- prefix-rewrite, run @ghc-pkg recache@, and pass the projected libdir
-- explicitly. Equivalence of the projected copy with the oracle store
-- closure is UNPROVEN; this record only binds the inputs such a future
-- step would need, and no claim beyond that is made here. The producer
-- record is never switched by this code: discovery, call sites, the CLI
-- surface, and the installer keep using 'FrontendProducerSeeds'
-- untouched.
--
-- Grammar (strict, mirrors the v1 producer record; nothing is
-- stripped): line 1 is exactly @projected 1@; line 2 is
-- @root \<canonical absolute projection root\>@; line 3 is
-- @libdir \<canonical absolute libdir\>@; the next 1..1024 lines are
-- @file \<canonical absolute path\> \<64 lowercase hex\>@ bindings (one
-- expected SHA-256 per projected file); the next 1..64 lines are
-- @store \<\/nix\/store\/ root\>@ original store roots in the exact
-- 'parseToolRuntimeRoots' entry format; the penultimate line is
-- @rewrite \<rule-id\>@ naming the deterministic rewrite rule; the last
-- line is @recache \<64 lowercase hex\>@ naming the expected recache
-- receipt hash. Bounds (reader-enforced): file <= 64 KiB, each line
-- <= 1024 bytes with each bound path <= 512 bytes, no blank lines,
-- no CR characters, duplicate file bindings rejected (store duplicates
-- rejected through the inherited root parser). A missing version line,
-- a wrong version, a relative path, an oversized file, an empty file,
-- or any malformed line refuses fail-closed with 'MalformedResource',
-- exactly like the producer record.
--
-- FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED: the producer record
-- is never switched by this code.
data FrontendProjectedSeeds = FrontendProjectedSeeds
  { projectedVersion :: String
  , projectedRoot :: FilePath
  , projectedLibdir :: FilePath
  , projectedFiles :: [(FilePath, String)]
  , projectedStoreRoots :: [FilePath]
  , projectedRewriteRule :: String
  , projectedRecacheSha256 :: String }
  deriving (Eq, Show)

-- | Strict parser of the v1 projected record. FUTURE ROUTE, NOT WIRED,
-- NO EQUIVALENCE CLAIMED: the producer record is never switched by
-- this code. Malformed, oversized, and empty inputs are refused with
-- 'MalformedResource', exactly like 'parseFrontendProducerSeeds'.
parseFrontendProjectedSeeds :: FilePath -> String -> Either ResourceRefusal FrontendProjectedSeeds
parseFrontendProjectedSeeds record raw = do
  unlessE (length raw <= 65536) MalformedResource record "frontend projected record exceeds 64 KiB"
  unlessE (not (null raw)) MalformedResource record "frontend projected record is empty"
  let rows = lines raw
  unlessE (all (\row -> not (null row) && length row <= 1024) rows)
    MalformedResource record "frontend projected record has a blank or overlong line"
  case rows of
    (first : rest) -> do
      unlessE (first == "projected 1") MalformedResource record
        "frontend projected record first line must be exactly 'projected 1'"
      case rest of
        (rootRow : libdirRow : body) -> do
          root <- taggedPath "root " rootRow
          libdir <- taggedPath "libdir " libdirRow
          let (fileRows, afterFiles) = spanRow "file " body
          unlessE (not (null fileRows) && length fileRows <= 1024) MalformedResource record
            "frontend projected record lists an out-of-bounds file binding count (want 1..1024)"
          let (storeRows, tailRows) = spanRow "store " afterFiles
          unlessE (not (null storeRows) && length storeRows <= 64) MalformedResource record
            "frontend projected record lists an out-of-bounds store root count (want 1..64)"
          case tailRows of
            [rewriteRow, recacheRow] -> do
              rule <- case stripPrefix "rewrite " rewriteRow of
                Just ident | validRewriteRule ident -> pure ident
                _ -> Left (ResourceRefusal MalformedResource record
                  "frontend projected record rewrite line must be 'rewrite <rule-id>'")
              receipt <- case stripPrefix "recache " recacheRow of
                Just hex | isSha hex -> pure hex
                _ -> Left (ResourceRefusal MalformedResource record
                  "frontend projected record recache line must be 'recache <64 lowercase hex>'")
              files <- mapM parseBinding fileRows
              unlessE (hasNoDups (map fst files))
                MalformedResource record "frontend projected record lists duplicate file bindings"
              roots <- parseToolRuntimeRoots record
                (unlines [suffix | Just suffix <- map (stripPrefix "store ") storeRows])
              pure (FrontendProjectedSeeds "1" root libdir files roots rule receipt)
            _ -> Left (ResourceRefusal MalformedResource record
              "frontend projected record must end with exactly one 'rewrite' line and one 'recache' line")
        _ -> Left (ResourceRefusal MalformedResource record
          "frontend projected record needs 'root' and 'libdir' lines after the version line")
    [] -> Left (ResourceRefusal MalformedResource record "frontend projected record is empty")
  where
    spanRow tag = span (\row -> case stripPrefix tag row of Just _ -> True; Nothing -> False)
    taggedPath tag row = case stripPrefix tag row of
      Just path | not (null path) -> checkProjectedPath path >> pure path
      _ -> Left (ResourceRefusal MalformedResource record
        ("frontend projected record line must start with '" ++ tag ++ "'"))
    checkProjectedPath path = do
      validPath record path
      unlessE (isAbsolute path && normalise path == path) MalformedResource record
        "frontend projected record path must be canonical absolute"
      unlessE (not (any (`elem` "\r\n") path)) MalformedResource record
        "frontend projected record path carries a line break"
      unlessE (length path <= 512) MalformedResource record
        "frontend projected record path is overlong"
    -- B3: total suffix split over one 'reverse' instead of the old
    -- 'last'/'init' partial shape. The last 64 characters are the
    -- hex digest, the character before them must be the separating
    -- space, and the remainder is the path; every other shape refuses
    -- with the same message as before.
    parseBinding row = case stripPrefix "file " row of
      Just rest -> case splitHexSuffix rest of
        Just (path, hex) -> checkProjectedPath path >> pure (path, hex)
        Nothing -> Left (ResourceRefusal MalformedResource record
          "frontend projected record file line must be 'file <canonical absolute path> <64 lowercase hex>'")
      Nothing -> Left (ResourceRefusal MalformedResource record
        "frontend projected record file line must be 'file <canonical absolute path> <64 lowercase hex>'")
    splitHexSuffix rest
      | length rest > 64 = case splitAt 64 (reverse rest) of
          (hexRev, ' ' : pathRev)
            | isSha hex -> Just (reverse pathRev, hex)
            where hex = reverse hexRev
          _ -> Nothing
      | otherwise = Nothing
    validRewriteRule ident = not (null ident) && length ident <= 128
      && all (`elem` (['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ "-._")) ident

-- | Verified projection handle: proof that every bound file re-hashed
-- to its recorded digest. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE
-- CLAIMED: only 'verifyFrontendProjectedSeeds' builds this value, only
-- 'resolveProjectedLibdir' consumes it, and the producer record is
-- never switched by this code.
newtype VerifiedFrontendProjectedSeeds = VerifiedFrontendProjectedSeeds
  { verifiedProjectedSeeds :: FrontendProjectedSeeds }
  deriving (Eq, Show)

-- | Pure re-hash verifier of the v1 projected record. FUTURE ROUTE, NOT
-- WIRED, NO EQUIVALENCE CLAIMED: the producer record is never switched
-- by this code. The caller supplies the re-hash observation per bound
-- file; a missing file or an unreadable root is reported by the caller
-- as a 'Left' refusal and fails closed here, exactly like a digest
-- mismatch. No filesystem, process, or ambient lookup is consulted.
verifyFrontendProjectedSeeds :: FrontendProjectedSeeds
  -> (FilePath -> Either ResourceRefusal String)
  -> Either ResourceRefusal VerifiedFrontendProjectedSeeds
verifyFrontendProjectedSeeds seeds rehash = do
  mapM_ checkFile (projectedFiles seeds)
  pure (VerifiedFrontendProjectedSeeds seeds)
  where
    checkFile (path, want) = do
      got <- rehash path
      unlessE (isSha got) MalformedResource path
        "projected re-hash provider returned malformed SHA-256"
      unlessE (got == want) DigestMismatch path
        "projected file changed; refusing substitution"

-- | Pure libdir-resolution policy for the projected route. FUTURE
-- ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED: the producer record is
-- never switched by this code. Precedence: the verified projection
-- libdir wins, and ONLY when a verified record is present; with no
-- verified record the function reports route-unavailable
-- ('MissingResource') instead of falling back to any guess -- no flag,
-- no baked path, and no ambient lookup is ever consulted here.
resolveProjectedLibdir :: Maybe VerifiedFrontendProjectedSeeds -> Either ResourceRefusal FilePath
resolveProjectedLibdir (Just (VerifiedFrontendProjectedSeeds seeds)) =
  Right (projectedLibdir seeds)
resolveProjectedLibdir Nothing = Left (ResourceRefusal MissingResource
  "frontend-projected-seeds"
  "projected route unavailable: no verified projection record; refusing guess")

-- | CONTRACT (v1, FUTURE ROUTE, NOT WIRED): deterministic projected-seed
-- build plan core. NO EQUIVALENCE CLAIMED.
--
-- Read-only store survey (no execution, no writes) of the pinned oracle
-- bound in @artifacts\/native-ghc\/manifest.json@ (@nix_output_path@ =
-- @\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14@;
-- the @runtime-closure.json@ output @fwm0rr1nq...@ is superseded and
-- absent on this host):
--
-- * @lib\/settings@: 0 @\/nix\/store@ refs; @$topdir@-relative tool
--   commands plus @Relative Global Package DB = package.conf.d@. TEXT,
--   relocatable as-is; no rewrite needed.
-- * @lib\/package.conf.d@: 54 of 54 @.conf@ files carry absolute
--   self-root refs (@import-dirs@, @library-dirs@, @data-dir@,
--   @haddock-*@) into
--   @...\/stage2\/store\/host\/aarch64-apple-darwin\/lib\/...@. TEXT,
--   line-oriented: a deterministic prefix-rewrite preserves semantics,
--   and the pinned @ghc-pkg recache@ regenerates @package.cache@.
-- * @.hi@ (2215 files, 44 with refs): 32 @Cabal-3.17.0.1@ files carry a
--   FOREIGN @-source@ root (@capwlpxv...-source@, baked diagnostic
--   source locations) plus one @eeee...@-scrubbed @Paths_Cabal@ entry;
--   5 @time@ + 6 @haskeline@ files carry SELF-root diagnostic source
--   paths (@stage2\/src\/...@); @Paths_haddock_api.hi@ carries SELF-root
--   LIVE baked @bin@\/@lib@ dirs (read as paths at runtime).
-- * @.a@\/@.o@ (102 files, 10 @.a@ + 8 @.o@ with refs): NUL-padded
--   fixed-width source-path slots (self @stage2\/src@\/@stage2\/build@,
--   plus foreign clang-wrapper\/apple-sdk DWARF in the two debug RTS
--   archives); diagnostic\/debug only, never read as paths.
-- * @.so@\/@.dylib@: none under the host @lib@; class absent.
-- * Mach-O load commands could not be inspected (@file@\/@otool@ are
--   denied by the sandbox); the byte-level validator below covers them
--   fail-closed over staged bytes.
-- * Pinned recache tool (exact store derivation, never ambient @PATH@):
--   @\<oracle\>\/stage2\/store\/host\/aarch64-apple-darwin\/bin\/ghc-pkg@
--   (see 'pinnedGhcPkgOf').
--
-- Per-class execution policy encoded below: TEXT rewrites at any length
-- with recache; BINARY-DIAGNOSTIC is copied VERBATIM, never rewritten
-- (the @.hi@ internal fingerprints and length-prefixed serialization
-- make any byte-rewrite semantically unprovable, while a byte-for-byte
-- copy preserves semantics trivially; stale diagnostic source paths
-- inside binaries are therefore accepted and documented, and TEXT
-- references still fail closed through the staged validator);
-- BINARY-LIVE-PATH (@Paths_*@ baked dirs) and anything else
-- are EXCLUDED with an explicit refusal. Hashing observations stay
-- INJECTED as functions, exactly like 'verifyFrontendProjectedSeeds'.
-- The producer record is never switched by this code: discovery, call
-- sites, the CLI surface, and the installer keep using
-- 'FrontendProducerSeeds' untouched.
--
-- FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
data ProjectedFileClass
  = ProjectedText
  | ProjectedBinaryDiagnostic
  | ProjectedBinaryLivePath
  | ProjectedOutOfScope
  deriving (Eq, Show)

-- | Ordered build steps. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE
-- CLAIMED: execution is owed to the Root heavy step; the pure core only
-- derives, rewrites, and validates.
data ProjectedBuildStep
  = VerifySourceHashes
  | StageCopy
  | ApplyRewrite
  | RecacheViaPinnedTool
  | ValidateNoUnresolvedAbsolutes
  | VerifyOutputHashes
  | AtomicPublish
  deriving (Eq, Show)

-- | Canonical build order. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE
-- CLAIMED.
projectedBuildOrder :: [ProjectedBuildStep]
projectedBuildOrder =
  [ VerifySourceHashes, StageCopy, ApplyRewrite, RecacheViaPinnedTool
  , ValidateNoUnresolvedAbsolutes, VerifyOutputHashes, AtomicPublish ]

-- | Planner input: the pinned oracle root plus the explicit per-file
-- classification (no guessing from extensions). FUTURE ROUTE, NOT
-- WIRED, NO EQUIVALENCE CLAIMED.
data ProjectedPolicy = ProjectedPolicy
  { policyOracleRoot :: FilePath
  , policyAllowedRules :: [String]
  , policyFileClasses :: [(FilePath, ProjectedFileClass)] }
  deriving (Eq, Show)

-- | Derived deterministic build plan. FUTURE ROUTE, NOT WIRED, NO
-- EQUIVALENCE CLAIMED: only 'deriveBuildPlan' builds this value, and
-- only the Root heavy step executes it.
data ProjectedSeedBuild = ProjectedSeedBuild
  { projectedPlanManifest :: FrontendProjectedSeeds
  , projectedPlanSteps :: [ProjectedBuildStep]
  , projectedPlanRule :: String
  , projectedPlanSourceRoot :: FilePath
  , projectedPlanDestRoot :: FilePath
  , projectedPlanRecacheTool :: FilePath
  , projectedPlanClasses :: [(FilePath, ProjectedFileClass)] }
  deriving (Eq, Show)

-- | Exact derivation of the pinned recache tool from the pinned oracle
-- root (survey: @stage2\/store\/host\/aarch64-apple-darwin\/bin\/ghc-pkg@
-- under the manifest @nix_output_path@). FUTURE ROUTE, NOT WIRED, NO
-- EQUIVALENCE CLAIMED: never an ambient @PATH@ lookup.
pinnedGhcPkgOf :: FilePath -> FilePath
pinnedGhcPkgOf oracle =
  oracle </> "stage2/store/host/aarch64-apple-darwin/bin/ghc-pkg"

-- | The single bounded rewrite rule id. Only this rule is implemented
-- by 'applyRewriteRule'; anything else refuses fail-closed.
knownProjectedRewriteRule :: String
knownProjectedRewriteRule = "prefix-rewrite-v1"

-- | Pure plan derivation from a verified manifest plus policy.
-- Fail-closed: an unknown rewrite rule, a policy oracle root outside
-- the manifest store roots, or a missing or excluded file class
-- refuses with the existing refusal type. Binary-diagnostic files need
-- no length check here: the executor copies that class verbatim, so
-- prefix lengths are irrelevant at plan time. FUTURE ROUTE, NOT WIRED,
-- NO EQUIVALENCE CLAIMED: the producer record is never switched by
-- this code.
deriveBuildPlan :: FrontendProjectedSeeds -> ProjectedPolicy -> Either ResourceRefusal ProjectedSeedBuild
deriveBuildPlan seeds policy = do
  let files = projectedFiles seeds
      rule = projectedRewriteRule seeds
      oracle = policyOracleRoot policy
      dest = projectedRoot seeds
  unlessE (not (null files) && length files <= 1024) MalformedResource planRecord
    "projected build plan needs 1..1024 manifest file bindings; refusing empty or oversized plan input"
  mapM_ checkBinding files
  unlessE (hasNoDups (map fst files)) MalformedResource planRecord
    "projected build plan lists duplicate file bindings; refusing malformed plan input"
  unlessE (rule == knownProjectedRewriteRule && rule `elem` policyAllowedRules policy)
    IncompatibleResource planRecord
    ("unknown projected rewrite rule '" ++ rule ++ "'; refusing out-of-scope plan")
  checkRoot oracle
  unlessE (oracle `elem` projectedStoreRoots seeds) IncompatibleResource planRecord
    "policy oracle root is not a manifest store root; refusing unbound plan"
  checkRoot dest
  unlessE (dest /= oracle) MalformedResource planRecord
    "projection root coincides with the oracle root; refusing vacuous plan"
  classes <- mapM (classifyFile (policyFileClasses policy)) files
  -- Verbatim-copy policy: binary-diagnostic files are staged byte-for-byte
  -- by 'executeProjectedBuild' (byte-rewriting @.hi@ fingerprints and
  -- length-prefixed serialization is semantically unprovable), so no
  -- prefix-length relation is required of the plan here.
  let tool = pinnedGhcPkgOf oracle
  unlessE (length tool <= 512) MalformedResource planRecord
    "derived recache tool path is overlong; refusing plan"
  pure (ProjectedSeedBuild seeds projectedBuildOrder rule oracle dest tool classes)
  where
    planRecord = "projected-build-plan"
    checkBinding (path, hex) = do
      validPath planRecord path
      unlessE (isAbsolute path && normalise path == path) MalformedResource planRecord
        "projected build plan path must be canonical absolute"
      unlessE (not (any (`elem` "\r\n") path)) MalformedResource planRecord
        "projected build plan path carries a line break"
      unlessE (length path <= 512) MalformedResource planRecord
        "projected build plan path is overlong"
      unlessE (isSha hex) MalformedResource planRecord
        "projected build plan binding must carry 64 lowercase SHA-256 hex digits"
    checkRoot root = do
      validPath planRecord root
      unlessE (isAbsolute root && normalise root == root) MalformedResource planRecord
        "projected build plan root must be canonical absolute"
      unlessE (length root <= 512) MalformedResource planRecord
        "projected build plan root is overlong"
    classifyFile table (path, _) = case lookup path table of
      Nothing -> Left (ResourceRefusal IncompatibleResource path
        "projected build plan has no policy file class for this bound file; refusing out-of-scope input")
      Just ProjectedBinaryLivePath -> Left (ResourceRefusal IncompatibleResource path
        "projected build excludes the live-path binary class (Paths-style baked dirs are read as paths at runtime); refusing")
      Just ProjectedOutOfScope -> Left (ResourceRefusal IncompatibleResource path
        "projected build excludes this out-of-scope file class; refusing")
      Just cls -> Right (path, cls)

-- | Bounded deterministic rewrite: the single known rule replaces every
-- non-overlapping occurrence of the source prefix with the destination
-- prefix, byte-exact over the observed content. Only the TEXT class is
-- rewritten: excluded classes refuse even when called directly, and the
-- binary-diagnostic class refuses too -- @.hi@ internal fingerprints
-- and length-prefixed serialization make any byte-rewrite semantically
-- unprovable, so the executor copies that class verbatim instead (stale
-- diagnostic paths accepted and documented there). FUTURE ROUTE, NOT
-- WIRED, NO EQUIVALENCE CLAIMED.
applyRewriteRule :: String -> ProjectedFileClass -> FilePath -> FilePath -> String -> Either ResourceRefusal String
applyRewriteRule rule cls from to content = do
  unlessE (rule == knownProjectedRewriteRule) IncompatibleResource rewriteRecord
    ("unknown projected rewrite rule '" ++ rule ++ "'; refusing")
  case cls of
    ProjectedText -> pure ()
    ProjectedBinaryDiagnostic -> Left (ResourceRefusal IncompatibleResource rewriteRecord
      "projected rewrite refuses the binary-diagnostic class: byte-rewriting .hi fingerprints/serialization is semantically unprovable; the executor copies this class verbatim; refusing")
    ProjectedBinaryLivePath -> Left (ResourceRefusal IncompatibleResource rewriteRecord
      "projected rewrite excludes the live-path binary class; refusing")
    ProjectedOutOfScope -> Left (ResourceRefusal IncompatibleResource rewriteRecord
      "projected rewrite excludes this out-of-scope file class; refusing")
  unlessE (not (null from) && isAbsolute from && normalise from == from)
    MalformedResource rewriteRecord
    "projected rewrite source prefix must be canonical absolute"
  unlessE (not (null to) && isAbsolute to && normalise to == to)
    MalformedResource rewriteRecord
    "projected rewrite destination prefix must be canonical absolute"
  unlessE (from /= to) MalformedResource rewriteRecord
    "projected rewrite source and destination coincide; refusing vacuous rewrite"
  pure (rewriteBytes from to content)
  where
    rewriteRecord = "projected-rewrite"
    -- B3: the source-prefix length is measured once, not re-derived
    -- per occurrence; matching still advances exactly one character
    -- on a miss, so output bytes are unchanged.
    rewriteBytes prefix replacement = go
      where
        plen = length prefix
        go [] = []
        go text@(c : cs)
          | prefix `isPrefixOf` text =
              replacement ++ go (drop plen text)
          | otherwise = c : go cs

-- | Fail-closed staged-output validator. Reports every staged file that
-- still carries a declared source prefix, plus every other absolute
-- @\/nix\/store\/@ reference the rewrite did not cover (foreign
-- diagnostic roots, debug slots, unexamined Mach-O load commands);
-- any hit refuses with the offending staged files listed. Malformed
-- validator inputs (no prefixes, no staged files, non-canonical paths)
-- refuse without scanning. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE
-- CLAIMED.
validateNoUnresolvedAbsolutes :: [FilePath] -> [(FilePath, String)] -> Either ResourceRefusal ()
validateNoUnresolvedAbsolutes prefixes staged = do
  unlessE (not (null prefixes)) MalformedResource validateRecord
    "no declared source prefixes; refusing unscoped validation"
  unlessE (not (null staged)) MalformedResource validateRecord
    "no staged files; refusing vacuous validation"
  mapM_ checkPrefix prefixes
  mapM_ checkStaged staged
  -- B3: the declared prefixes are deduplicated once for the whole
  -- validation instead of per staged file, and the offender set is
  -- collected over one sorted pass. Duplicate prefixes never changed
  -- the 'any'/'isInfixOf' verdicts, so refusals are identical.
  let uniqPrefixes = dedupSorted prefixes
  case dedupSorted (concatMap (offendersIn uniqPrefixes) staged) of
    [] -> pure ()
    offenders@((firstFile, _) : _) -> Left (ResourceRefusal InvalidResourcePath firstFile
      ("unresolved absolute store reference(s) remain in the staged projection: "
        ++ unwords [file ++ ":" ++ ref | (file, ref) <- offenders]
        ++ "; refusing projected publication"))
  where
    validateRecord = "projected-validate"
    checkPrefix prefix = do
      validPath validateRecord prefix
      unlessE (isAbsolute prefix && normalise prefix == prefix)
        MalformedResource validateRecord
        "declared source prefix must be canonical absolute"
      unlessE (length prefix <= 512) MalformedResource validateRecord
        "declared source prefix is overlong"
    checkStaged (file, _) = do
      validPath validateRecord file
      unlessE (isAbsolute file && normalise file == file) MalformedResource validateRecord
        "staged file path must be canonical absolute"
      unlessE (length file <= 512) MalformedResource validateRecord
        "staged file path is overlong"
    offendersIn declared (file, content) =
      [(file, prefix) | prefix <- declared, prefix `isInfixOf` content]
      ++ [(file, ref)
         | ref <- dedupSorted (uncoveredStoreRefs content)
         , not (any (`isPrefixOf` ref) declared)]
    -- B3: single left-to-right marker scan. The old shape enumerated
    -- 'tails content' (one suffix per character) and re-tested the
    -- marker on each; this walk advances one character per step and
    -- extracts at most once per position, so overlapping markers are
    -- still each reported exactly like the suffix enumeration did.
    uncoveredStoreRefs content = scan content
      where
        scan [] = []
        scan text@(_ : rest)
          | storeMarker `isPrefixOf` text = extract text : scan rest
          | otherwise = scan rest
        extract text =
          storeMarker ++ take 120 (takeWhile storeChar (drop markerLen text))
        markerLen = length storeMarker
    storeMarker = "/nix/store/"
    storeChar c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
      || ('0' <= c && c <= '9') || c `elem` "+-._/="

-- | Pure output-hash verifier for the verify-output-hashes step.
-- Mirrors 'verifyFrontendProjectedSeeds': the caller injects the
-- re-hash observation per staged file; a missing file, a malformed
-- provider digest, or a mismatch fails closed with the existing
-- refusal type. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
verifyProjectedOutputHashes :: [(FilePath, String)] -> (FilePath -> Either ResourceRefusal String) -> Either ResourceRefusal ()
verifyProjectedOutputHashes wants rehash = do
  unlessE (not (null wants)) MalformedResource "projected-output-hashes"
    "no expected output digests; refusing vacuous verification"
  mapM_ check wants
  where
    check (path, want) = do
      got <- rehash path
      unlessE (isSha got) MalformedResource path
        "projected output re-hash provider returned malformed SHA-256"
      unlessE (got == want) DigestMismatch path
        "projected output file changed; refusing substitution"

-- | CONTRACT (v1, FUTURE ROUTE, NOT WIRED): bounded staging limits for
-- the projected-seed executor. NO EQUIVALENCE CLAIMED.
--
-- The executor holds staged file contents in memory while rewriting,
-- so both dimensions are bounded: per-file bytes cap any single read,
-- and total bytes cap the staging directory. The producer record is
-- never switched by this code: discovery, call sites, the CLI surface,
-- and the installer keep using 'FrontendProducerSeeds' untouched.
data ProjectedStageLimits = ProjectedStageLimits
  { limitMaxFileBytes :: Int
  , limitMaxTotalBytes :: Int }
  deriving (Eq, Show)

-- | Maximum bytes accepted for any single staged file (16 MiB).
-- Sized from the committed survey in the builder contract above: 54
-- line-oriented @.conf@ files (bytes each), 2215 @.hi@ files, and 102
-- @.a@\/@.o@ archives including the two debug RTS archives (the largest
-- single files, single-digit MiB); no @.so@\/@.dylib@ under the host
-- lib. 16 MiB clears the largest surveyed archive with headroom while
-- bounding rewrite memory. A sized bound, not a measured guarantee.
-- FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
maxProjectedFileBytes :: Int
maxProjectedFileBytes = 16777216

-- | Maximum summed bytes accepted for one staged projection (1 GiB).
-- Sized from the same survey: the full closure (2215 @.hi@ files plus
-- archives) is low hundreds of MiB, so 1 GiB stages it with headroom
-- while bounding staging disk. A sized bound, not a measured
-- guarantee. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
maxProjectedTotalBytes :: Int
maxProjectedTotalBytes = 1073741824

-- | Default limits pairing the two justified constants. FUTURE ROUTE,
-- NOT WIRED, NO EQUIVALENCE CLAIMED.
defaultProjectedStageLimits :: ProjectedStageLimits
defaultProjectedStageLimits =
  ProjectedStageLimits maxProjectedFileBytes maxProjectedTotalBytes

-- | CONTRACT (v1, FUTURE ROUTE, NOT WIRED): pinned-recache invocation
-- for the staged projection. NO EQUIVALENCE CLAIMED.
--
-- The request binds the exact tool ('pinnedGhcPkgOf' of the plan oracle
-- root, never an ambient @PATH@ lookup), the staging directory to
-- recache, and the plan rewrite rule. The receipt carries the tool that
-- actually ran plus its content hash, which the executor compares
-- against the manifest @projectedRecacheSha256@. The production runner
-- (a supervised call through the @ProcAdapter@\/@SupervisedCapture@
-- seam) is integrator\/Root owned and NOT this slice: this module only
-- injects the runner type, imports no process package, and spawns
-- nothing. The producer record is never switched by this code.
data ProjectedRecacheRequest = ProjectedRecacheRequest
  { recacheTool :: FilePath
  , recacheStageDir :: FilePath
  , recacheRule :: String }
  deriving (Eq, Show)

-- | Recache receipt: the tool that ran plus its content hash. FUTURE
-- ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
data ProjectedRecacheReceipt = ProjectedRecacheReceipt
  { recacheReceiptTool :: FilePath
  , recacheReceiptHash :: String }
  deriving (Eq, Show)

-- | Injected recache runner. The production supervisor binding is
-- integrator\/Root owned, NOT this slice. FUTURE ROUTE, NOT WIRED, NO
-- EQUIVALENCE CLAIMED.
type ProjectedRecacheRunner =
  ProjectedRecacheRequest -> IO (Either ResourceRefusal ProjectedRecacheReceipt)

-- | Pure libdir-relative placement for tree-structured staging.
-- Both inputs must be canonical absolute; the result is the source
-- path relative to the libdir, refused fail-closed with
-- 'InvalidResourcePath' when the source is not strictly under the
-- libdir (uncontained, an absolute derived placement, or any segment
-- climbing out via '..'; 'makeRelative' leaves uncontained sources
-- absolute on this filepath, while other versions may yield '..').
-- FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
projectedTreeRelpath :: FilePath -> FilePath -> Either ResourceRefusal FilePath
projectedTreeRelpath libdir source = do
  validPath libdir libdir
  unlessE (isAbsolute libdir && normalise libdir == libdir) MalformedResource libdir
    "projected tree placement libdir must be canonical absolute; refusing"
  validPath source source
  unlessE (isAbsolute source && normalise source == source) MalformedResource source
    "projected tree placement source must be canonical absolute; refusing"
  let rel = makeRelative libdir source
  unlessE (not (isAbsolute rel) && rel /= "." && rel /= ""
    && all (/= "..") (splitDirectories rel))
    InvalidResourcePath source
    "projected tree placement escapes the libdir; refusing uncontained source"
  unlessE (length rel <= 512) MalformedResource source
    "projected tree placement is overlong; refusing"
  pure rel

-- | CONTRACT (v1, FUTURE ROUTE, NOT WIRED): every effect the
-- projected-seed executor may perform, injected by the caller. NO
-- EQUIVALENCE CLAIMED.
--
-- Production bindings (real filesystem operations plus the supervised
-- pinned-tool recache) are integrator\/Root owned and NOT this slice;
-- checks inject hermetic stubs over owned temp dirs. No effect is read
-- from the ambient environment here: hashing, reads, writes, copies,
-- sizes, existence, staging, publishing, cleanup, and the recache call
-- all arrive as fields. The producer record is never switched by this
-- code.
data ProjectedOps = ProjectedOps
  { opsRehash :: FilePath -> IO (Either ResourceRefusal String)
  , opsReadText :: FilePath -> IO (Either ResourceRefusal String)
  , opsWriteText :: FilePath -> String -> IO (Either ResourceRefusal ())
  , opsCopyFile :: FilePath -> FilePath -> IO (Either ResourceRefusal ())
  , opsFileSize :: FilePath -> IO (Either ResourceRefusal Integer)
  , opsExists :: FilePath -> IO Bool
  , opsStage :: IO FilePath
  , opsPublish :: FilePath -> FilePath -> IO (Either ResourceRefusal ())
  , opsCleanup :: FilePath -> IO ()
  , opsRecache :: ProjectedRecacheRunner }

-- | Build receipt: the pinned tool that ran, the manifest-bound recache
-- hash, the publish destination, and every manifest source path paired
-- with its published output path. Only 'executeProjectedBuild' builds
-- this value. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE CLAIMED.
data ProjectedBuildReceipt = ProjectedBuildReceipt
  { buildReceiptTool :: FilePath
  , buildReceiptHash :: String
  , buildReceiptDest :: FilePath
  , buildReceiptFiles :: [(FilePath, String)] }
  deriving (Eq, Show)

-- | Effectful executor for a derived 'ProjectedSeedBuild', running the
-- canonical 'projectedBuildOrder' step for step. FUTURE ROUTE, NOT
-- WIRED, NO EQUIVALENCE CLAIMED: the producer record is never switched
-- by this code.
--
-- * VerifySourceHashes: every manifest binding is re-hashed through
--   'opsRehash' and compared to its recorded digest (pre-staging, so no
--   cleanup is owed yet).
-- * StageCopy: a staging directory is acquired through 'opsStage'; each
--   bound file is copied there verbatim under its libdir-relative
--   tree path (@staging/<relpath>@ via 'projectedTreeRelpath' against
--   the conventional oracle libdir, replacing the flat @staging-N@
--   names; no path traversal: the manifest path reaches the
--   filesystem only through the refused-escape gate). Missing
--   classes, live-path binaries, and out-of-scope files refuse here.
-- * ApplyRewrite: staged TEXT files are rewritten in place through the
--   pure 'applyRewriteRule'; staged binaries are left untouched
--   (verbatim-copy policy: byte-rewriting @.hi@ fingerprints and
--   length-prefixed serialization is semantically unprovable, so no
--   rewrite is attempted and stale diagnostic paths inside binaries are
--   accepted).
-- * RecacheViaPinnedTool: the tool must equal 'pinnedGhcPkgOf' of the
--   plan oracle (an ambient tool refuses); the injected runner is
--   called, and the receipt tool and hash must equal the pinned tool
--   and the manifest @projectedRecacheSha256@.
-- * ValidateNoUnresolvedAbsolutes: run over the staged TEXT outputs
--   with the manifest store roots as declared prefixes. Binaries are
--   covered by the verbatim hash-equality argument instead: the copy
--   plus the output-hash check below prove staged bytes equal verified
--   source bytes, so no rewrite could have introduced or removed a
--   reference there; TEXT references still fail closed here.
-- * VerifyOutputHashes: binary staged files re-hash through 'opsRehash'
--   to the manifest source digest; TEXT staged bytes must equal the
--   pure rewrite of the re-read verified source.
-- * AtomicPublish: the destination must not pre-exist (refusing
--   overwrite); the production publisher links to the retained staging tree.
--
-- Size gates ('ProjectedStageLimits' per-file and total bounds) run
-- after staging is acquired. Best-effort 'opsCleanup' runs on a
-- pre-publication refusal or exception. A thrown publication is ambiguous
-- and retains staging; a publisher returning Left must not have published.
-- Acquisition must clean up if it throws after creating a staging path.
executeProjectedBuild :: ProjectedSeedBuild -> ProjectedStageLimits -> ProjectedOps
  -> IO (Either ResourceRefusal ProjectedBuildReceipt)
executeProjectedBuild plan limits ops = do
  if null files
    then pure (Left (ResourceRefusal MalformedResource "projected-execution"
      "no manifest file bindings; refusing vacuous execution"))
    else if projectedPlanSteps plan /= projectedBuildOrder
    then pure (Left (ResourceRefusal IncompatibleResource "projected-execution"
      "plan steps differ from the canonical projected build order; refusing out-of-order execution"))
    else if tool /= pinnedGhcPkgOf oracle
    then pure (Left (ResourceRefusal IncompatibleResource tool
      "recache tool is not the pinned oracle ghc-pkg; refusing ambient tool"))
    else if dest == oracle
    then pure (Left (ResourceRefusal MalformedResource "projected-execution"
      "projection root coincides with the oracle root; refusing vacuous execution"))
    else do
      verified <- verifySources
      case verified of
        Left refusal -> pure (Left refusal)
        Right () -> mask $ \restore -> do
          staging <- opsStage ops
          prepared <- restore (runStaged staging)
            `onException` swallowProjectedCleanup ops staging
          case prepared of
            Left refusal -> do
              swallowProjectedCleanup ops staging
              pure (Left refusal)
            Right (receipt, outputs) -> do
              -- An exception after publication starts is ambiguous: a link
              -- may already point to staging, so retain it in that case.
              outcome <- restore (runPublish staging receipt outputs)
              case outcome of
                Left refusal -> do
                  swallowProjectedCleanup ops staging
                  pure (Left refusal)
                Right published -> pure (Right published)
  where
    seeds = projectedPlanManifest plan
    files = projectedFiles seeds
    rule = projectedPlanRule plan
    oracle = projectedPlanSourceRoot plan
    dest = projectedPlanDestRoot plan
    tool = projectedPlanRecacheTool plan
    classes = projectedPlanClasses plan
    wantRecache = projectedRecacheSha256 seeds
    prefixes = projectedStoreRoots seeds
    verifySources = go files
      where
        go [] = pure (Right ())
        go ((source, want) : rest) = do
          outcome <- opsRehash ops source
          case outcome of
            Left refusal -> pure (Left refusal)
            Right got
              | not (isSha got) -> pure (Left (ResourceRefusal MalformedResource source
                  "projected source re-hash provider returned malformed SHA-256"))
              | got /= want -> pure (Left (ResourceRefusal DigestMismatch source
                  "projected source file changed; refusing substitution"))
              | otherwise -> go rest
    runStaged staging =
      checkSizes staging `andThen` \() ->
      stageFiles staging `andThen` \outputs ->
      applyStagedRewrite outputs `andThen` \() ->
      runRecache staging `andThen` \receipt ->
      runValidate outputs `andThen` \() ->
      runVerifyHashes outputs `andThen` \() ->
      checkDestination `andThen` \() ->
      pure (Right (receipt, outputs))
    checkDestination = do
      exists <- opsExists ops dest
      if exists
        then pure (Left (ResourceRefusal InvalidResourcePath dest
          "projected publish destination already exists; refusing overwrite"))
        else pure (Right ())
    andThen action next = do
      outcome <- action
      case outcome of
        Left refusal -> pure (Left refusal)
        Right value -> next value
    checkSizes staging = go 0 files
      where
        go _ [] = pure (Right ())
        go total ((source, _) : rest) = do
          outcome <- opsFileSize ops source
          case outcome of
            Left refusal -> pure (Left refusal)
            Right size
              | size > fromIntegral (limitMaxFileBytes limits) ->
                  pure (Left (ResourceRefusal MalformedResource source
                    "projected staged file exceeds the per-file byte bound; refusing oversized input"))
              | total + size > fromIntegral (limitMaxTotalBytes limits) ->
                  pure (Left (ResourceRefusal MalformedResource staging
                    "projected staging exceeds the total byte bound; refusing oversized input"))
              | otherwise -> go (total + size) rest
    stageFiles staging = go files
      where
        -- Conventional oracle libdir layout per the builder-contract
        -- survey above (settings, package.conf.d, archives all under
        -- <oracle>/lib): staged files mirror the libdir subtree at
        -- staging/<relpath>. Sources outside the oracle libdir refuse
        -- fail-closed through 'projectedTreeRelpath'.
        libdir = oracle </> "lib"
        go [] = pure (Right [])
        go ((source, _) : rest) = do
          case projectedTreeRelpath libdir source of
            Left refusal -> pure (Left refusal)
            Right rel -> do
              let staged = staging </> rel
              outcome <- stageOne source staged
              case outcome of
                Left refusal -> pure (Left refusal)
                Right entry -> do
                  later <- go rest
                  case later of
                    Left refusal -> pure (Left refusal)
                    Right entries -> pure (Right (entry : entries))
        stageOne source staged = case lookup source classes of
          Nothing -> pure (Left (ResourceRefusal IncompatibleResource source
            "projected execution has no policy file class for this bound file; refusing out-of-scope input"))
          Just ProjectedBinaryLivePath -> pure (Left (ResourceRefusal IncompatibleResource source
            "projected execution excludes the live-path binary class (Paths-style baked dirs are read as paths at runtime); refusing"))
          Just ProjectedOutOfScope -> pure (Left (ResourceRefusal IncompatibleResource source
            "projected execution excludes this out-of-scope file class; refusing"))
          Just cls -> do
            outcome <- opsCopyFile ops source staged
            case outcome of
              Left refusal -> pure (Left refusal)
              Right () -> pure (Right (source, staged, cls))
    applyStagedRewrite outputs = go outputs
      where
        go [] = pure (Right ())
        go ((_, staged, cls) : rest) = do
          outcome <- rewriteOne staged cls
          case outcome of
            Left refusal -> pure (Left refusal)
            Right () -> go rest
        rewriteOne staged ProjectedText = do
          readOutcome <- opsReadText ops staged
          case readOutcome of
            Left refusal -> pure (Left refusal)
            Right content -> case applyRewriteRule rule ProjectedText oracle dest content of
              Left refusal -> pure (Left refusal)
              Right rewritten -> opsWriteText ops staged rewritten
        rewriteOne _ ProjectedBinaryDiagnostic = pure (Right ())
        rewriteOne _ ProjectedBinaryLivePath = pure (Left (ResourceRefusal IncompatibleResource
          "projected-execution"
          "projected execution excludes the live-path binary class; refusing"))
        rewriteOne _ ProjectedOutOfScope = pure (Left (ResourceRefusal IncompatibleResource
          "projected-execution"
          "projected execution excludes this out-of-scope file class; refusing"))
    runRecache staging = do
      let request = ProjectedRecacheRequest tool staging rule
      outcome <- opsRecache ops request
      case outcome of
        Left refusal -> pure (Left refusal)
        Right receipt
          | recacheReceiptTool receipt /= tool -> pure (Left (ResourceRefusal IncompatibleResource
              (recacheReceiptTool receipt)
              "projected recache receipt names a different tool than the pinned oracle ghc-pkg; refusing"))
          | recacheReceiptHash receipt /= wantRecache -> pure (Left (ResourceRefusal DigestMismatch tool
              "projected recache receipt hash does not match the manifest recache digest; refusing"))
          | otherwise -> pure (Right receipt)
    runValidate outputs = do
      readOutcome <- readStagedText outputs
      case readOutcome of
        Left refusal -> pure (Left refusal)
        Right stagedTexts -> pure (validateNoUnresolvedAbsolutes prefixes stagedTexts)
      where
        readStagedText [] = pure (Right [])
        readStagedText ((_, staged, cls) : rest) = case cls of
          ProjectedText -> do
            outcome <- opsReadText ops staged
            case outcome of
              Left refusal -> pure (Left refusal)
              Right content -> do
                later <- readStagedText rest
                case later of
                  Left refusal -> pure (Left refusal)
                  Right pairs -> pure (Right ((staged, content) : pairs))
          _ -> readStagedText rest
    runVerifyHashes outputs = go outputs
      where
        go [] = pure (Right ())
        go ((source, staged, cls) : rest) = do
          outcome <- checkOne source staged cls
          case outcome of
            Left refusal -> pure (Left refusal)
            Right () -> go rest
        checkOne source staged cls = case cls of
          ProjectedBinaryDiagnostic -> do
            outcome <- opsRehash ops staged
            case outcome of
              Left refusal -> pure (Left refusal)
              Right got
                | not (isSha got) -> pure (Left (ResourceRefusal MalformedResource staged
                    "projected staged re-hash provider returned malformed SHA-256"))
                | otherwise -> case lookup source files of
                    Nothing -> pure (Left (ResourceRefusal MalformedResource source
                      "projected execution lost the manifest binding for a staged binary; refusing"))
                    Just want
                      | got == want -> pure (Right ())
                      | otherwise -> pure (Left (ResourceRefusal DigestMismatch staged
                          "projected staged binary differs from the verified source bytes; refusing substitution"))
          ProjectedText -> do
            sourceOutcome <- opsReadText ops source
            case sourceOutcome of
              Left refusal -> pure (Left refusal)
              Right sourceContent -> case applyRewriteRule rule ProjectedText oracle dest sourceContent of
                Left refusal -> pure (Left refusal)
                Right expected -> do
                  stagedOutcome <- opsReadText ops staged
                  case stagedOutcome of
                    Left refusal -> pure (Left refusal)
                    Right stagedContent
                      | stagedContent == expected -> pure (Right ())
                      | otherwise -> pure (Left (ResourceRefusal DigestMismatch staged
                          "projected staged text does not equal the rewrite of the verified source; refusing substitution"))
          ProjectedBinaryLivePath -> pure (Left (ResourceRefusal IncompatibleResource source
            "projected execution excludes the live-path binary class; refusing"))
          ProjectedOutOfScope -> pure (Left (ResourceRefusal IncompatibleResource source
            "projected execution excludes this out-of-scope file class; refusing"))
    runPublish staging receipt outputs = do
      outcome <- opsPublish ops staging dest
      case outcome of
        Left refusal -> pure (Left refusal)
        Right () -> pure (Right (ProjectedBuildReceipt tool (recacheReceiptHash receipt) dest
          [(source, dest </> makeRelative staging staged) | (source, staged, _) <- outputs]))

-- | Best-effort staging cleanup that never masks the refusal it
-- accompanies: synchronous cleanup exceptions are swallowed, while
-- asynchronous cancellation is propagated. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE
-- CLAIMED.
swallowProjectedCleanup :: ProjectedOps -> FilePath -> IO ()
swallowProjectedCleanup ops path = do
  outcome <- try (opsCleanup ops path) :: IO (Either SomeException ())
  case outcome of
    Left err -> case fromException err :: Maybe SomeAsyncException of
      Just _ -> throwIO err
      Nothing -> pure ()
    Right () -> pure ()
