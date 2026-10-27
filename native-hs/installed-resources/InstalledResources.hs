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
  , nativeEnvelopePath, envelopeSnapshotRequests
  , expectedProfile, schemaSha256, installLayout, selectInstallHome
  , parseBootIndex, parseFrontendTools, parseToolRuntimeRoots, seedRootsCoveredBy
  , FrontendProducerSeeds (..), parseFrontendProducerSeeds
  , EnvelopeProducerSeeds (..), parseEnvelopeProducerSeeds
  , FrontendProjectedSeeds (..), parseFrontendProjectedSeeds
  , VerifiedFrontendProjectedSeeds (..), verifyFrontendProjectedSeeds
  , resolveProjectedLibdir
  , ProjectedFileClass (..), ProjectedBuildStep (..), ProjectedSeedBuild (..)
  , ProjectedPolicy (..), projectedBuildOrder, pinnedGhcPkgOf
  , deriveBuildPlan, applyRewriteRule
  , validateNoUnresolvedAbsolutes, verifyProjectedOutputHashes
  , discoverInstalledResources
  , discoverInstalledResourcesAt, verifyResourceDigests, refusalExitCode
  , bootValidationObligation, noteBootValidation
  ) where

import Control.Exception (Exception, IOException, evaluate, throwIO, try)
import Control.Monad (forM, unless, when)
import Data.Bits ((.&.), (.|.))
import Data.Char (isSpace, ord)
import Data.List (isInfixOf, isPrefixOf, nub, sort, stripPrefix, tails)
import Jstg.Json (JVal (..), parseJson)
import System.Directory
  ( canonicalizePath, doesDirectoryExist, doesFileExist, getPermissions
  , makeAbsolute, readable )
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath
  ( (</>), isAbsolute, normalise, searchPathSeparator, takeDirectory, takeFileName )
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

-- | Expected profile, NOT inferred from the host or an unverified jar.
expectedProfile :: [(String, String)]
expectedProfile =
  [ ("source_profile", "stable-ghc-9.14"), ("ghc_version", "9.14")
  , ("base", "4.22.0.0"), ("jstg_abi", "jstg-2.2-draft")
  , ("rts_abi", "ghc-jvm-rts-0.4-draft"), ("jdk_profile", "jdk-25")
  , ("machine_model", "jvm64"), ("word_bits", "64") ]

-- | Existing validator's immutable schema contract, not a generated golden.
schemaSha256 :: String
schemaSha256 = "28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11"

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
  unlessE (length raw == 65 && last raw == '\n' && isSha (take 64 raw))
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
  unlessE (length raw == 65 && last raw == '\n' && isSha (take 64 raw))
    MalformedResource record (label ++ " must be exactly 64 lowercase hex digits followed by LF")
  pure (take 64 raw)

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
  unlessE (length (nub roots) == length roots) MalformedResource record "tool runtime record lists duplicate entries"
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
seedRootsCoveredBy :: [FilePath] -> [FilePath] -> Bool
seedRootsCoveredBy seeds roots = all (`elem` roots) seeds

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
  -- The producer record is bound to the accepted frontend identity: a
  -- record emitted for a different frontend binary (stale copy, swapped
  -- install) refuses here even when its roots are individually valid.
  -- The installed binary itself stays digest-bound through the
  -- existing "frontend" request below.
  unless (producerFrontendSha256 producer == frontHash)
    (refuse MalformedResource (frontendProducerSeedsRecord layout)
      "frontend producer record is stale: frontend SHA does not match the accepted index")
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
      requests =
        [ DigestRequest "frontend" (frontendExe layout) (Just frontHash)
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
    contains needle hay = any (\tailText -> take (length needle) tailText == needle) (tails hay)
    tails [] = [[]]
    tails s@(_:rest) = s : tails rest

object :: FilePath -> JVal -> Either ResourceRefusal [(String, JVal)]
object p (JObj obj) = do
  unlessE (length (nub (map fst obj)) == length obj) MalformedResource p "duplicate JSON object key"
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
              unlessE (length (nub (map fst files)) == length files)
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
    parseBinding row = case stripPrefix "file " row of
      Just rest | length rest > 64 ->
        let hex = drop (length rest - 64) rest
            padded = take (length rest - 64) rest
        in if isSha hex && not (null padded) && last padded == ' '
           then let path = init padded
                in checkProjectedPath path >> pure (path, hex)
           else Left (ResourceRefusal MalformedResource record
             "frontend projected record file line must be 'file <canonical absolute path> <64 lowercase hex>'")
      _ -> Left (ResourceRefusal MalformedResource record
        "frontend projected record file line must be 'file <canonical absolute path> <64 lowercase hex>'")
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
-- Per-class builder policy encoded below: TEXT rewrites at any length
-- with recache; BINARY-DIAGNOSTIC rewrites only when length-preserving
-- (length-prefixed @.hi@ serialization, fixed NUL-padded object
-- fields); BINARY-LIVE-PATH (@Paths_*@ baked dirs) and anything else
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
-- the manifest store roots, a missing or excluded file class, or a
-- length-changing rewrite over binary-diagnostic files refuses with
-- the existing refusal type. FUTURE ROUTE, NOT WIRED, NO EQUIVALENCE
-- CLAIMED: the producer record is never switched by this code.
deriveBuildPlan :: FrontendProjectedSeeds -> ProjectedPolicy -> Either ResourceRefusal ProjectedSeedBuild
deriveBuildPlan seeds policy = do
  let files = projectedFiles seeds
      rule = projectedRewriteRule seeds
      oracle = policyOracleRoot policy
      dest = projectedRoot seeds
  unlessE (not (null files) && length files <= 1024) MalformedResource planRecord
    "projected build plan needs 1..1024 manifest file bindings; refusing empty or oversized plan input"
  mapM_ checkBinding files
  unlessE (length (nub (map fst files)) == length files) MalformedResource planRecord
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
  let needsFixedWidth = any ((== ProjectedBinaryDiagnostic) . snd) classes
  unlessE (not needsFixedWidth || length oracle == length dest)
    IncompatibleResource planRecord
    "length-changing prefix rewrite is invalid for the binary-diagnostic class; refusing plan"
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
-- prefix, byte-exact over the observed content. Excluded classes
-- refuse even when called directly; the binary-diagnostic class
-- additionally requires a length-preserving prefix pair so fixed-width
-- fields and length-prefixed serialization stay valid. FUTURE ROUTE,
-- NOT WIRED, NO EQUIVALENCE CLAIMED.
applyRewriteRule :: String -> ProjectedFileClass -> FilePath -> FilePath -> String -> Either ResourceRefusal String
applyRewriteRule rule cls from to content = do
  unlessE (rule == knownProjectedRewriteRule) IncompatibleResource rewriteRecord
    ("unknown projected rewrite rule '" ++ rule ++ "'; refusing")
  case cls of
    ProjectedBinaryLivePath -> Left (ResourceRefusal IncompatibleResource rewriteRecord
      "projected rewrite excludes the live-path binary class; refusing")
    ProjectedOutOfScope -> Left (ResourceRefusal IncompatibleResource rewriteRecord
      "projected rewrite excludes this out-of-scope file class; refusing")
    _ -> pure ()
  unlessE (not (null from) && isAbsolute from && normalise from == from)
    MalformedResource rewriteRecord
    "projected rewrite source prefix must be canonical absolute"
  unlessE (not (null to) && isAbsolute to && normalise to == to)
    MalformedResource rewriteRecord
    "projected rewrite destination prefix must be canonical absolute"
  unlessE (from /= to) MalformedResource rewriteRecord
    "projected rewrite source and destination coincide; refusing vacuous rewrite"
  when (cls == ProjectedBinaryDiagnostic && length from /= length to)
    (Left (ResourceRefusal IncompatibleResource rewriteRecord
      "length-changing rewrite is invalid for the binary-diagnostic class; refusing"))
  pure (rewriteBytes from to content)
  where
    rewriteRecord = "projected-rewrite"
    rewriteBytes _ _ [] = []
    rewriteBytes prefix replacement text@(c : cs)
      | prefix `isPrefixOf` text =
          replacement ++ rewriteBytes prefix replacement (drop (length prefix) text)
      | otherwise = c : rewriteBytes prefix replacement cs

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
  case sort (nub (concatMap (offendersIn prefixes) staged)) of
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
      [(file, prefix) | prefix <- nub declared, prefix `isInfixOf` content]
      ++ [(file, ref)
         | ref <- nub (uncoveredStoreRefs content)
         , not (any (`isPrefixOf` ref) declared)]
    uncoveredStoreRefs content =
      [ storeMarker ++ take 120 (takeWhile storeChar (drop (length storeMarker) tailText))
      | tailText <- tails content
      , storeMarker `isPrefixOf` tailText ]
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
