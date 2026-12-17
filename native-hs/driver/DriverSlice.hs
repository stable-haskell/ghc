-- SPDX-License-Identifier: Apache-2.0
-- | Pure CLI/resource-discovery slice mirroring the accepted driver surface.
--
-- Reference (read-only, never edited by this slice):
-- @scripts/jvm_unknown_java25_ghc.py@ (thin wrapper: @--help@/@--version@
-- handled locally, everything else delegated) and @scripts/ghc_jvm.py@
-- @executable_command@ (the canonical source-to-executable-JAR operation).
--
-- This module performs no I/O beyond inspecting the @argv@ list it is
-- given: 'parseArgs' is a total pure function. 'discoverResources' is
-- the original pure refusal stub. Real read-only discovery lives in
-- 'discoverResourcesAt'/'discoverResourcesIO': install-home resolution
-- (@--home@, @GHC_JVM_HOME@, install prefix, in that precedence) plus
-- metadata-only @access(2)@ probes for the jdk-home record, the
-- boot-library index, and the frontend binary. Discovery never writes,
-- spawns processes, or touches the network, and every gap is an
-- explicit 'ResourceRefusal' (never an exception, never a guess).
-- The Java 25 probe and per-file boot-library re-verification stay
-- with the Python driver.
module DriverSlice
  ( -- * Constants mirroring the driver
    progName
  , targetName
  , driverVersion
  , defaultTimeoutSecs
  , defaultOutputJar
  , defaultOptLevel
    -- * Pure request model
  , OptLevel (..)
  , CompileRequest (..)
  , DriverRequest (..)
  , ParseError (..)
  , parseArgs
  , parseErrorExitCode
  , renderParseError
    -- * Resource-discovery stub (pure refusals, no I/O)
  , ResolvedTools (..)
  , ResourceRefusal (..)
  , discoverResources
  , refusalExitCode
    -- * Real read-only discovery (metadata probes only, base only)
  , resolveInstallHome
  , installToolsFor
  , discoverResourcesAt
  , discoverResourcesIO
    -- * Atomic-output contract (pure model only, no I/O)
  , stagingDirFor
  , buildingPathFor
  , PublishEvent (..)
  , publishOrderOk
  , resolveVisibleArtifact
    -- * Total path helpers (single strict pass each)
  , hasHsSuffix
  , breakLastSlash
  , dropTrailingSlash
  ) where

import Control.Exception (IOException, try)
import Data.List (isSuffixOf)
import System.Environment (lookupEnv)
import System.Posix.Files (fileAccess)

-- | Pinned toolchain identity for the imports above: GHC 9.14
-- (binary sha256 4239868a...; @ghc --version@ reports
-- @The Glorious Glasgow Haskell Compilation System, version 9.14@)
-- with provisioned boot packages base-4.22.0.0 and unix-2.8.8.0
-- (package db names @base-4.22.0.0.conf@, @unix-2.8.8.0.conf@).
-- No cabal, no extra packages, no handwritten FFI: metadata probes go
-- through the provisioned @fileAccess@ call.

-- | Installed command name (@scripts/jvm_unknown_java25_ghc.py@: @PROG@).
progName :: String
progName = "jvm-unknown-java25-ghc"

-- | Compile target (@TARGET@).
targetName :: String
targetName = "jvm-unknown-java25"

-- | Driver version line (@DRIVER_VERSION@/@DEMO_VERSION@).
driverVersion :: String
driverVersion =
  "jvm-unknown-java25-ghc 0.1 (target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25)"

-- | Per-step wall-clock limit in seconds (@TIMEOUT@).
defaultTimeoutSecs :: Double
defaultTimeoutSecs = 1800

-- | Default output jar when @-o@ is absent (@Main.jar@ beside cwd).
defaultOutputJar :: String
defaultOutputJar = "Main.jar"

-- | Default optimisation level (@-O1@ for the executable operation).
defaultOptLevel :: OptLevel
defaultOptLevel = OptO1

-- | Optimisation level; @-O0@ and @-O1@ are mutually exclusive.
data OptLevel = OptO0 | OptO1
  deriving (Eq, Show)

-- | A validated compile request. Field defaults mirror the driver:
-- output defaults to 'defaultOutputJar', level to 'defaultOptLevel',
-- timeout to 'defaultTimeoutSecs'.
--
-- 'crHome' and 'crPruneMetadata' are EXPERIMENTAL-ONLY programmatic
-- inputs: the public CLI surface (the wrapper's @--help@: source,
-- @-o@, @-O0@\/@-O1@, @--timeout@, @--timings@, @--version@) accepts
-- neither @--home@ nor @--prune-metadata@, so 'parseArgs' rejects both
-- as 'UnknownOption'. They may be set only through an explicit
-- experimental discovery selector calling 'discoverResourcesAt'
-- directly; this changes no user-default behavior.
data CompileRequest = CompileRequest
  { crSource        :: FilePath
  , crOutput        :: FilePath
  , crOptLevel      :: OptLevel
  , crTimeoutSecs   :: Double
  , crHome          :: Maybe FilePath
  , crPruneMetadata :: Bool
  , crShowTimings   :: Bool
  } deriving (Eq, Show)

-- | Top-level request. 'ShowHelp' wins over 'ShowVersion', mirroring the
-- wrapper's check order (@-h@/@--help@ first, then @--version@).
data DriverRequest
  = ShowHelp
  | ShowVersion
  | Compile CompileRequest
  deriving (Eq, Show)

-- | Every parse failure exits 2 (usage), like the driver's @argparse@
-- errors and explicit usage refusals.
data ParseError
  = UnknownOption String
  | MissingOptionValue String
  | MutuallyExclusiveOpt
  | MissingSource
  | TooManySources [FilePath]
  | BadTimeout String
  | NonHsSource FilePath
  deriving (Eq, Show)

-- | Exit status for any 'ParseError': 2 (usage/unsupported option).
parseErrorExitCode :: ParseError -> Int
parseErrorExitCode _ = 2

-- | Human-readable rendering of a 'ParseError'.
renderParseError :: ParseError -> String
renderParseError err = progName ++ ": " ++ case err of
  UnknownOption opt ->
    "unsupported option: " ++ opt
  MissingOptionValue opt ->
    "option needs a value: " ++ opt
  MutuallyExclusiveOpt ->
    "-O0 and -O1 are mutually exclusive"
  MissingSource ->
    "need one existing .hs file"
  TooManySources srcs ->
    "need exactly one .hs file, got: " ++ unwords srcs
  BadTimeout raw ->
    "could not parse --timeout value: " ++ raw
  NonHsSource src ->
    "need one existing .hs file, got: " ++ src

-- | Pure @argv@ parser (program name excluded). No I/O: file existence,
-- install-tree layout, and JDK probes are deliberately not consulted
-- here; see 'discoverResources'.
parseArgs :: [String] -> Either ParseError DriverRequest
parseArgs argv
  | any (`elem` ["-h", "--help"]) eligible = Right ShowHelp
  | "--version" `elem` eligible = Right ShowVersion
  | otherwise = Compile <$> parseCompile argv
  where
    -- Help/version surfaces only count in the eligible region: the
    -- scan stops at the @--@ end-of-options marker and skips the
    -- value consumed by @-o@\/@--output@\/@--timeout@, so a help or
    -- version spelling used as an option value (or as an operand
    -- after @--@) stays data instead of hijacking the surface.
    -- Help still wins over version within the eligible region.
    eligible = surfaceTokens argv

-- | Tokens in which a help\/version surface may appear: everything
-- before @--@, minus option-value tokens. Attached spellings
-- (@-oFILE@, @--output=FILE@, @--timeout=N@) are single tokens and
-- never equal a surface spelling, so they pass through untouched.
surfaceTokens :: [String] -> [String]
surfaceTokens [] = []
surfaceTokens ("--" : _rest) = []
surfaceTokens ("-o" : _val : rest) = surfaceTokens rest
surfaceTokens ("--output" : _val : rest) = surfaceTokens rest
surfaceTokens ("--timeout" : _val : rest) = surfaceTokens rest
surfaceTokens (token : rest) = token : surfaceTokens rest

-- | Accumulator for the compile-option walk. Sources accumulate
-- reversed ('pSourcesRev') so each argument appends in O(1) instead of
-- the old O(n) @pSource ++ [arg]@; 'finish' reverses once, keeping the
-- reported order byte-identical.
data Partial = Partial
  { pSourcesRev :: [FilePath]
  , pOutput   :: Maybe FilePath
  , pOptO0    :: Bool
  , pOptO1    :: Bool
  , pTimeout  :: Maybe Double
  , pHome     :: Maybe FilePath
  , pPrune    :: Bool
  , pTimings  :: Bool
  }

emptyPartial :: Partial
emptyPartial = Partial [] Nothing False False Nothing Nothing False False

parseCompile :: [String] -> Either ParseError CompileRequest
parseCompile argv = walk argv emptyPartial >>= finish
  where
    walk :: [String] -> Partial -> Either ParseError Partial
    walk [] p = Right p
    walk ("--" : rest) p =
      Right (p { pSourcesRev = reverse rest ++ pSourcesRev p })
    walk ("-O0" : rest) p = walk rest (p { pOptO0 = True })
    walk ("-O1" : rest) p = walk rest (p { pOptO1 = True })
    walk ("--timings" : rest) p = walk rest (p { pTimings = True })
    -- NOTE: @--home@/@--home=@ and @--prune-metadata@ are NOT public
    -- CLI surface (absent from the wrapper's @--help@), so they fall
    -- through to 'UnknownOption' below. 'crHome'/'crPruneMetadata' stay
    -- settable only programmatically (experimental selectors).
    walk ["-o"] _ = Left (MissingOptionValue "-o")
    walk ["--output"] _ = Left (MissingOptionValue "--output")
    walk ["--timeout"] _ = Left (MissingOptionValue "--timeout")
    walk ("-o" : val : rest) p = walk rest (p { pOutput = Just val })
    walk ("--output" : val : rest) p = walk rest (p { pOutput = Just val })
    walk ("--timeout" : val : rest) p =
      parseTimeout val >>= \t -> walk rest (p { pTimeout = Just t })
    walk (arg : rest) p
      | Just val <- stripPrefix "-o" arg, not (null val) =
          walk rest (p { pOutput = Just val })
      | Just val <- stripPrefix "--output=" arg =
          if null val
            then Left (MissingOptionValue "--output")
            else walk rest (p { pOutput = Just val })
      | Just val <- stripPrefix "--timeout=" arg =
          parseTimeout val >>= \t -> walk rest (p { pTimeout = Just t })
      | isOption arg = Left (UnknownOption arg)
      | otherwise = walk rest (p { pSourcesRev = arg : pSourcesRev p })
    finish :: Partial -> Either ParseError CompileRequest
    finish p
      | pOptO0 p && pOptO1 p = Left MutuallyExclusiveOpt
      | otherwise = case reverse (pSourcesRev p) of
          [] -> Left MissingSource
          [src]
            | hasHsSuffix src -> Right CompileRequest
                { crSource = src
                , crOutput = maybe defaultOutputJar id (pOutput p)
                , crOptLevel =
                    if pOptO0 p then OptO0 else OptO1
                , crTimeoutSecs = maybe defaultTimeoutSecs id (pTimeout p)
                , crHome = pHome p
                , crPruneMetadata = pPrune p
                , crShowTimings = pTimings p
                }
            | otherwise -> Left (NonHsSource src)
          srcs -> Left (TooManySources srcs)

-- | Accept a fully-consumed 'Double' literal; anything else fails
-- closed like the driver's @type=float@ rejection (exit 2).
parseTimeout :: String -> Either ParseError Double
parseTimeout raw = case reads raw of
  [(t, "")]
    -- Fail closed on non-finite or non-positive values: @reads@
    -- accepts @NaN@\/@Infinity@ spellings and negative\/zero
    -- numbers, none of which name a usable wall-clock bound.
    | not (isNaN t) && not (isInfinite t) && t > 0 -> Right t
  _ -> Left (BadTimeout raw)

-- Note [B3 Driver Sub-B3 Slice Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The input-size-dependent loops in this module are linearized
-- without changing a single verdict, path, or event ordering:
--
-- * 'hasHsSuffix' decides the suffix with one explicit strict
--   recursion carrying the last three bytes (plus a length count)
--   instead of the 'length' plus 'drop' traversals.
-- * 'stripTrailingSlashes' (inside 'installToolsFor'),
--   'dropTrailingSlash', and 'breakLastSlash' split at the last
--   slash with one explicit strict recursion each (remembering the
--   last separator index or the end of the last non-slash run)
--   instead of the double-'reverse' plus repeated 'init'\/'last'
--   copies. The lone-@/@ and empty-path verdicts are unchanged.
-- * 'parseArgs' already accumulates sources on a reversed spine
--   ('pSourcesRev'); 'publishOrderOk' is already a single pass.
--   Neither is touched.
--
-- No flag, no toggle, no benchmark-name rule: every rule is keyed on
-- list shapes and literal spellings only.

-- | The driver fails closed on anything that is not an existing @.hs@
-- file; the suffix half of that check is pure and lives here, while
-- the existence half needs I/O and stays outside this slice. The
-- suffix is decided by one explicit strict recursion carrying the
-- element count and the last three bytes instead of 'length' plus
-- 'drop'. See Note [B3 Driver Sub-B3 Slice Perf].
hasHsSuffix :: FilePath -> Bool
hasHsSuffix src =
  let (n, last3) = go (0 :: Int, []) src
  in n > 3 && last3 == ".hs"
  where
    go :: (Int, String) -> String -> (Int, String)
    go acc [] = acc
    go acc (c : rest) =
      let acc' = step acc c
      in acc' `seq` go acc' rest
    step (n, kept) c =
      let n' = n + 1
          kept' = case kept of
            [_, b, d] -> [b, d, c]
            short -> short ++ [c]
      in n' `seq` kept' `seq` (n', kept')

isOption :: String -> Bool
isOption ('-' : _ : _) = True
isOption _             = False

stripPrefix :: String -> String -> Maybe String
stripPrefix [] ys = Just ys
stripPrefix _ [] = Nothing
stripPrefix (x : xs) (y : ys)
  | x == y = stripPrefix xs ys
  | otherwise = Nothing

-- | Install-tree tool paths. Kept as a record so the future native
-- discovery fills exactly the paths the driver validates
-- (@discover_executable_tools@: frontend, compiler/rts jars, rts
-- classes, native dir, licenses, boot-library index, validator home
-- and records, JDK record, frontend-tools record).
data ResolvedTools = ResolvedTools
  { toolFrontend        :: FilePath
  , toolCompilerJar     :: FilePath
  , toolRtsJar          :: FilePath
  , toolValidatorHome   :: FilePath
  , toolBootlibIndex    :: FilePath
  , toolJdkRecord       :: FilePath
  , toolFrontendTools   :: FilePath
  } deriving (Eq, Show)

-- | Explicit refusal: native resource discovery is unimplemented.
-- The detail always names what was not attempted and where it lives
-- in the accepted driver instead.
newtype ResourceRefusal = ResourceDiscoveryUnimplemented
  { refusalDetail :: String
  } deriving (Eq, Show)

-- | Exit status for any 'ResourceRefusal': 2 (missing resource), like
-- the driver's install-tree/JDK/boot-library refusals.
refusalExitCode :: ResourceRefusal -> Int
refusalExitCode _ = 2

-- | Resource-discovery stub: pure, performs no I/O. 'ShowHelp' and
-- 'ShowVersion' need no resources ('Nothing'); every 'Compile'
-- request is refused with an explicit unimplemented refusal naming
-- the discovery the Python driver would perform instead.
discoverResources
  :: DriverRequest -> Either ResourceRefusal (Maybe ResolvedTools)
discoverResources ShowHelp = Right Nothing
discoverResources ShowVersion = Right Nothing
discoverResources (Compile req) =
  Left (ResourceDiscoveryUnimplemented (unwords
    [ "native resource discovery is unimplemented for source"
    , crSource req ++ ";"
    , "not attempted: install-home resolution"
    , "(GHC_JVM_HOME, --home, install prefix), install-tree tool"
    , "validation, Java 25 probe, jsonschema probe, or boot-library"
    , "index re-verification; use scripts/ghc_jvm.py"
    , "executable_command instead."
    ]))

-- | Pure install-home resolution: @--home@ wins, then @GHC_JVM_HOME@,
-- then the explicit install prefix. Empty values count as absent and
-- fall through. A 'Left' names the unresolvable home explicitly.
resolveInstallHome
  :: Maybe FilePath -- ^ @--home@ value ('crHome')
  -> Maybe String   -- ^ @GHC_JVM_HOME@ value
  -> FilePath       -- ^ explicit install prefix argument
  -> Either ResourceRefusal FilePath
resolveInstallHome mHome mEnv prefix =
  case firstPresent [mHome, mEnv] of
    Just home -> Right home
    Nothing
      | null prefix -> Left (ResourceDiscoveryUnimplemented
          ("no install home: --home absent, GHC_JVM_HOME unset or empty,"
           ++ " and no install prefix provided; refusing to guess."))
      | otherwise -> Right prefix
  where
    firstPresent :: [Maybe String] -> Maybe FilePath
    firstPresent [] = Nothing
    firstPresent (Just h : rest)
      | null h = firstPresent rest
      | otherwise = Just h
    firstPresent (Nothing : rest) = firstPresent rest

-- | Pure install-tree layout mapping, mirroring
-- @scripts\/ghc_jvm.py discover_executable_tools@ (the authority for
-- the source PREFIX layout): the frontend binary, compiler\/RTS jars,
-- validator home, boot-library index, JDK record, and frontend-tools
-- record under the given install prefix. Jars live under
-- @libexec\/ghc-jvm\/jvm\/@ (not @lib\/jvm\/@); the boot-library index
-- lives under @share\/ghc-jvm\/@.
installToolsFor :: FilePath -> ResolvedTools
installToolsFor rawHome =
  let home = dropTrailingSlash rawHome
      lib = home ++ "/libexec/ghc-jvm"
      share = home ++ "/share/ghc-jvm"
  in ResolvedTools
    { toolFrontend = lib ++ "/frontend/bin/ghc-jvm-frontend"
    , toolCompilerJar = lib ++ "/jvm/ghc-jvm-compiler.jar"
    , toolRtsJar = lib ++ "/jvm/ghc-jvm-rts.jar"
    , toolValidatorHome = lib
    , toolBootlibIndex = share ++ "/bootlib.index.json"
    , toolJdkRecord = lib ++ "/jdk-home.txt"
    , toolFrontendTools = lib ++ "/frontend-tools-path.txt"
    }
  -- The old local 'stripTrailingSlashes' was byte-identical to the
  -- top-level 'dropTrailingSlash'; the single-pass definition below
  -- serves both call sites. See Note [B3 Driver Sub-B3 Slice Perf].

-- | Real read-only discovery with an explicit environment value (kept
-- separate from 'discoverResourcesIO' so checks stay deterministic).
-- 'ShowHelp' and 'ShowVersion' need no resources ('Right Nothing',
-- no I/O). A 'Compile' request resolves the install home, then probes
-- exactly three tool records: the jdk-home record (present+readable),
-- the boot-library index (present+readable), and the frontend binary
-- (present+executable). The first gap is an explicit named refusal.
-- Performs no writes, spawns no processes, uses no network, and never
-- throws: every probe failure is a 'Left'.
discoverResourcesAt
  :: FilePath -- ^ explicit install prefix argument (last resort)
  -> Maybe String -- ^ @GHC_JVM_HOME@ value
  -> DriverRequest
  -> IO (Either ResourceRefusal (Maybe ResolvedTools))
discoverResourcesAt _ _ ShowHelp = return (Right Nothing)
discoverResourcesAt _ _ ShowVersion = return (Right Nothing)
discoverResourcesAt prefix mEnv (Compile req) =
  case resolveInstallHome (crHome req) mEnv prefix of
    Left refusal -> return (Left refusal)
    Right home -> do
      let tools = installToolsFor home
      gap <- firstGap
        [ checkReadable home (toolJdkRecord tools) "jdk-home record"
        , checkReadable home (toolBootlibIndex tools) "bootlib index"
        , checkExecutable home (toolFrontend tools) "frontend binary"
        ]
      case gap of
        Just refusal -> return (Left refusal)
        Nothing -> return (Right (Just tools))
  where
    firstGap :: [IO (Maybe ResourceRefusal)] -> IO (Maybe ResourceRefusal)
    firstGap [] = return Nothing
    firstGap (probe : rest) = do
      hit <- probe
      case hit of
        Just refusal -> return (Just refusal)
        Nothing -> firstGap rest

-- | Real read-only discovery reading @GHC_JVM_HOME@ from the process
-- environment. Same contract as 'discoverResourcesAt': no writes, no
-- spawned processes, no network, never throws.
discoverResourcesIO
  :: FilePath -- ^ explicit install prefix argument (last resort)
  -> DriverRequest
  -> IO (Either ResourceRefusal (Maybe ResolvedTools))
discoverResourcesIO prefix req = do
  eEnv <- try (lookupEnv "GHC_JVM_HOME")
    :: IO (Either IOException (Maybe String))
  discoverResourcesAt prefix (either (const Nothing) id eEnv) req

-- | Metadata-only probe through the provisioned @unix@ boot package:
-- 'True' when the access check succeeds, 'False' on absence\/denial,
-- 'Left' when even the probe throws (for example a NUL byte in the
-- path). Never throws. No handwritten FFI.
probeAccess :: FilePath -> Bool -> Bool -> Bool -> IO (Either String Bool)
probeAccess path wantRead _wantWrite wantExec = do
  result <- try (fileAccess path wantRead False wantExec)
    :: IO (Either IOException Bool)
  case result of
    Left err -> return (Left (show err))
    Right ok -> return (Right ok)

-- | Refuse unless the path exists and is readable.
checkReadable
  :: FilePath -> FilePath -> String -> IO (Maybe ResourceRefusal)
checkReadable home path desc = do
  exists <- probeAccess path False False False
  case exists of
    Left detail -> return (Just (ResourceDiscoveryUnimplemented
      ("cannot probe " ++ desc ++ " at " ++ path
       ++ " under install tree " ++ home ++ ": " ++ detail)))
    Right False -> return (Just (ResourceDiscoveryUnimplemented
      ("install tree " ++ home ++ " is missing " ++ desc
       ++ ": " ++ path)))
    Right True -> do
      readable <- probeAccess path True False False
      case readable of
        Left detail -> return (Just (ResourceDiscoveryUnimplemented
          ("cannot probe readability of " ++ desc ++ " at " ++ path
           ++ " under install tree " ++ home ++ ": " ++ detail)))
        Right False -> return (Just (ResourceDiscoveryUnimplemented
          ("install tree " ++ home ++ " has an unreadable " ++ desc
           ++ ": " ++ path ++ "; refusing to guess.")))
        Right True -> return Nothing

-- | Atomic-output contract: pure model of the @scripts\/ghc_jvm.py@
-- 'executable_build' staging plus publish discipline. Performs no I/O
-- and owns no rename primitive. The driver publishes through a unique
-- owned staging dir on the OUTPUT filesystem
-- (@tempfile.mkdtemp(prefix=out.name + ".staging-", dir=out.parent)@:
-- same dir implies same filesystem implies atomic @os.replace@),
-- assembles bytes at @\<stage\>\/out.jar@, attests\/validates bytes
-- BEFORE @os.replace(building, out)@ (production validation, and the
-- prune path's sha attestation bound to the exact staged bytes), and
-- on any step failure leaves the previous successful artifact
-- untouched while removing scratch. These helpers fix the path shape
-- and the event ordering so checks execute them; the real
-- mkdtemp\/rename\/sha I/O seam stays a proposal below, never
-- implemented here.
--
-- Proposed (NOT implemented, recorded seam limitation): a future
-- native publisher would need exactly
--
-- > atomicPublish :: FilePath -> FilePath -> IO (Either PublishRefusal ())
-- > -- @atomicPublish staged out@: POSIX rename(2) @staged@ onto @out@
-- > -- on the same filesystem, owning no staging-dir creation and no
-- > -- byte hashing itself; every validation\/attestation stays in the
-- > -- pure 'publishOrderOk' gate above. 'PublishRefusal' names the
-- > -- failed rename precondition (cross-filesystem staging, missing
-- > -- staged bytes, or rename error) and exits 5 like the driver's
-- > -- assembly\/prune failures, never 0 on a partial publish.
--
-- Until that primitive exists with an accepted ADR, native code must
-- keep delegating publication to the Python driver.

-- | Staging-dir path computation: the parent dir of OUT joined with
-- @\<base\>.staging-\<uniq\>@, mirroring the driver's
-- @prefix=out.name + ".staging-"@ under @dir=out.parent@. The @uniq@
-- token stands for the mkdtemp suffix the OS supplies at runtime;
-- this pure function fixes the shape (staging beside OUT, hence the
-- same filesystem, hence an atomic rename) without touching the
-- filesystem. Total: a bare file name stages under @"."@, matching
-- @Path("Main.jar").parent@.
stagingDirFor :: FilePath -> String -> FilePath
stagingDirFor out uniq =
  let dir = dirNameOf out
      sep = if "/" `isSuffixOf` dir then "" else "/"
  in dir ++ sep ++ baseNameOf out ++ ".staging-" ++ uniq

-- | Staged-artifact path: @\<stage\>\/out.jar@, mirroring the driver's
-- @building = stage \/ "out.jar"@ (and the prune path's
-- @staged = prune_stage \/ "out.jar"@).
buildingPathFor :: FilePath -> FilePath
buildingPathFor stage = dropTrailingSlash stage ++ "/out.jar"

-- | Publish-lifecycle events in driver order. 'EvAssembled' records a
-- write of staged bytes; 'EvValidated' records that every gate passed
-- and the exact staged bytes were attested (validation plus the prune
-- path's sha binding); 'EvPublished' is the @os.replace@ onto OUT;
-- 'EvFailed' is any step failure (frontend, compiler, assembly,
-- prune validation, or helper).
data PublishEvent
  = EvAssembled
  | EvValidated
  | EvPublished
  | EvFailed
  deriving (Eq, Show)

-- | Hash-before-publish ordering gate. 'EvPublished' is allowed only
-- while an attestation of the exact staged bytes holds: 'EvValidated'
-- sets it, while 'EvAssembled' (fresh bytes) and 'EvFailed' clear it,
-- so stale attestations and failure-then-publish without
-- re-validation are rejected, and a retry must re-assemble and
-- re-attest before publishing. Total and pure.
publishOrderOk :: [PublishEvent] -> Bool
publishOrderOk = go False
  where
    go :: Bool -> [PublishEvent] -> Bool
    go _ [] = True
    go _ (EvAssembled : rest) = go False rest
    go _ (EvValidated : rest) = go True rest
    go attested (EvPublished : rest) = attested && go attested rest
    go _ (EvFailed : rest) = go False rest

-- | Visible-artifact resolution: what a reader sees at OUT after the
-- build settles. Success publishes the staged bytes; any failure
-- leaves the previous successful artifact ('Nothing' on a first
-- build, hence no OUT) untouched, and staged content never leaks.
-- Total and pure.
resolveVisibleArtifact
  :: Maybe FilePath -- ^ previous successful artifact at OUT
  -> FilePath       -- ^ staged artifact bytes
  -> Bool           -- ^ every step succeeded and bytes were attested
  -> Maybe FilePath
resolveVisibleArtifact _previous staged True = Just staged
resolveVisibleArtifact previous _staged False = previous

-- | Last path component, ignoring trailing slashes.
baseNameOf :: FilePath -> FilePath
baseNameOf p = case breakLastSlash (dropTrailingSlash p) of
  Nothing -> dropTrailingSlash p
  Just (_, base) -> base

-- | Parent directory: @"."@ for a bare name (mirroring
-- @Path("Main.jar").parent@), @"/"@ for a top-level absolute path.
dirNameOf :: FilePath -> FilePath
dirNameOf p = case breakLastSlash (dropTrailingSlash p) of
  Nothing -> "."
  Just (dir, _) -> if null dir then "/" else dir

-- | Split at the last @/@: @Just (dir, base)@, or 'Nothing' when
-- there is no slash. One explicit strict recursion remembers the
-- last separator index instead of the double-'reverse' split.
-- See Note [B3 Driver Sub-B3 Slice Perf].
breakLastSlash :: FilePath -> Maybe (FilePath, FilePath)
breakLastSlash s = case go (Nothing, 0 :: Int) s of
  (Nothing, _) -> Nothing
  (Just i, _) -> Just (take i s, drop (i + 1) s)
  where
    go :: (Maybe Int, Int) -> String -> (Maybe Int, Int)
    go acc [] = acc
    go acc (c : rest) =
      let acc' = step acc c
      in acc' `seq` go acc' rest
    step (acc, i) c =
      let i' = i + 1
      in i' `seq` (if c == '/' then Just i else acc, i')

-- | Strip trailing slashes, keeping a lone @"/"@ intact. One
-- explicit strict recursion records the end of the last non-slash
-- run; a fully slashed nonempty path keeps a single slash.
-- Byte-identical to the old repeated-'init' loop.
-- See Note [B3 Driver Sub-B3 Slice Perf].
dropTrailingSlash :: FilePath -> FilePath
dropTrailingSlash p =
  let stripped = take kept p
  in if null stripped && not (null p) then "/" else stripped
  where
    (kept, _) = go (0 :: Int, 0 :: Int) p
    go :: (Int, Int) -> String -> (Int, Int)
    go acc [] = acc
    go acc (c : rest) =
      let acc' = step acc c
      in acc' `seq` go acc' rest
    step (lastKeep, i) c =
      let i' = i + 1
      in i' `seq` if c == '/' then (lastKeep, i') else (i', i')

-- | Refuse unless the path exists and is executable.
checkExecutable
  :: FilePath -> FilePath -> String -> IO (Maybe ResourceRefusal)
checkExecutable home path desc = do
  exists <- probeAccess path False False False
  case exists of
    Left detail -> return (Just (ResourceDiscoveryUnimplemented
      ("cannot probe " ++ desc ++ " at " ++ path
       ++ " under install tree " ++ home ++ ": " ++ detail)))
    Right False -> return (Just (ResourceDiscoveryUnimplemented
      ("install tree " ++ home ++ " is missing " ++ desc
       ++ ": " ++ path)))
    Right True -> do
      runnable <- probeAccess path False False True
      case runnable of
        Left detail -> return (Just (ResourceDiscoveryUnimplemented
          ("cannot probe executability of " ++ desc ++ " at " ++ path
           ++ " under install tree " ++ home ++ ": " ++ detail)))
        Right False -> return (Just (ResourceDiscoveryUnimplemented
          ("install tree " ++ home ++ " has a non-executable " ++ desc
           ++ ": " ++ path ++ "; refusing to guess.")))
        Right True -> return Nothing
