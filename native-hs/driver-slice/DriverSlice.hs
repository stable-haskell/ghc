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
  ) where

import Control.Exception (SomeException, try)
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
  | any (`elem` ["-h", "--help"]) argv = Right ShowHelp
  | "--version" `elem` argv = Right ShowVersion
  | otherwise = Compile <$> parseCompile argv

-- | Accumulator for the compile-option walk.
data Partial = Partial
  { pSource   :: [FilePath]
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
      Right (p { pSource = pSource p ++ rest })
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
      | otherwise = walk rest (p { pSource = pSource p ++ [arg] })
    finish :: Partial -> Either ParseError CompileRequest
    finish p
      | pOptO0 p && pOptO1 p = Left MutuallyExclusiveOpt
      | otherwise = case pSource p of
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
  [(t, "")] -> Right t
  _         -> Left (BadTimeout raw)

-- | The driver fails closed on anything that is not an existing @.hs@
-- file; the suffix half of that check is pure and lives here, while
-- the existence half needs I/O and stays outside this slice.
hasHsSuffix :: FilePath -> Bool
hasHsSuffix src = drop (length src - 3) src == ".hs" && length src > 3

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
  let home = stripTrailingSlashes rawHome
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
  where
    stripTrailingSlashes :: FilePath -> FilePath
    stripTrailingSlashes p
      | length p > 1 && last p == '/' = stripTrailingSlashes (init p)
      | otherwise = p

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
    :: IO (Either SomeException (Maybe String))
  discoverResourcesAt prefix (either (const Nothing) id eEnv) req

-- | Metadata-only probe through the provisioned @unix@ boot package:
-- 'True' when the access check succeeds, 'False' on absence\/denial,
-- 'Left' when even the probe throws (for example a NUL byte in the
-- path). Never throws. No handwritten FFI.
probeAccess :: FilePath -> Bool -> Bool -> Bool -> IO (Either String Bool)
probeAccess path wantRead _wantWrite wantExec = do
  result <- try (fileAccess path wantRead False wantExec)
    :: IO (Either SomeException Bool)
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
