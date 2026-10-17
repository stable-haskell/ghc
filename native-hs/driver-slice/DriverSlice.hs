-- SPDX-License-Identifier: Apache-2.0
-- | Pure CLI/resource-discovery slice mirroring the accepted driver surface.
--
-- Reference (read-only, never edited by this slice):
-- @scripts/jvm_unknown_java25_ghc.py@ (thin wrapper: @--help@/@--version@
-- handled locally, everything else delegated) and @scripts/ghc_jvm.py@
-- @executable_command@ (the canonical source-to-executable-JAR operation).
--
-- This module performs no I/O beyond inspecting the @argv@ list it is
-- given: 'parseArgs' is a total pure function, and 'discoverResources'
-- refuses every request that would need install-tree, JDK, or index
-- access with an explicit unimplemented refusal. Real discovery
-- (@GHC_JVM_HOME@\/@--home@\/install-prefix resolution, install-tree
-- tool validation, the Java 25 probe, boot-library index
-- re-verification) stays with the Python driver.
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
  ) where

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
    walk ("--prune-metadata" : rest) p = walk rest (p { pPrune = True })
    walk ["-o"] _ = Left (MissingOptionValue "-o")
    walk ["--output"] _ = Left (MissingOptionValue "--output")
    walk ["--timeout"] _ = Left (MissingOptionValue "--timeout")
    walk ["--home"] _ = Left (MissingOptionValue "--home")
    walk ("-o" : val : rest) p = walk rest (p { pOutput = Just val })
    walk ("--output" : val : rest) p = walk rest (p { pOutput = Just val })
    walk ("--timeout" : val : rest) p =
      parseTimeout val >>= \t -> walk rest (p { pTimeout = Just t })
    walk ("--home" : val : rest) p = walk rest (p { pHome = Just val })
    walk (arg : rest) p
      | Just val <- stripPrefix "-o" arg, not (null val) =
          walk rest (p { pOutput = Just val })
      | Just val <- stripPrefix "--output=" arg =
          if null val
            then Left (MissingOptionValue "--output")
            else walk rest (p { pOutput = Just val })
      | Just val <- stripPrefix "--timeout=" arg =
          parseTimeout val >>= \t -> walk rest (p { pTimeout = Just t })
      | Just val <- stripPrefix "--home=" arg =
          if null val
            then Left (MissingOptionValue "--home")
            else walk rest (p { pHome = Just val })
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
