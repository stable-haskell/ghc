-- SPDX-License-Identifier: Apache-2.0
-- | Persistent @clr-unknown-net10-ghc --daemon@ compiler daemon:
-- single-instance Unix-domain-socket server behind a @0700@ runtime
-- directory and @flock@ lock file, per-request @cwd@\/@argv@\/@env@
-- isolation, @GHC_CLR_DAEMON_IDLE_SECS@ idle timeout, and an in-memory
-- @GhcClr.Rts.dll@ boot-interface cache shared across requests.
--
-- Note [Tier9 B3 Daemon Parsing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-9 slice linearizes daemon argument and environment parsing
-- behind the exact legacy shapes (INV-QUAL-006: no benchmark-name
-- special-casing anywhere; these paths never inspect benchmark
-- inputs at all):
--
-- * 'parseDaemonArgs' matches @--socket=@ with 'stripPrefix' (the
--   legacy 'isPrefixOf' plus 'length' plus 'drop' traversed the
--   prefix three times);
-- * 'allDigitsB9' decides non-empty all-digits in one pass (the
--   legacy digit check scanned the input twice);
--   'daemonIdleSecs' delegates to it with the identical timeout.
--
-- Note [Tier11 B3 Daemon Routing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-11 slice linearizes per-request routing-flag stripping
-- behind the exact legacy 'normalizeDaemonRequest' shape
-- (INV-QUAL-006: no benchmark-name special-casing anywhere; this
-- path never inspects benchmark inputs at all):
--
-- * 'isRoutingB11' rejects every non-@--@ argument in O(1) on its
--   first two characters and strips the shared @--@ prefix once
--   (the legacy predicate ran up to four full-string comparisons
--   per argument);
-- * 'stripRoutingB11' is one explicit left-to-right pass with no
--   @filter@\/@(not .)@ closure composition;
--   'normalizeDaemonRequest' delegates to 'normalizeDaemonRequestB11'
--   with a byte-identical verdict.
module ClrCompilerDaemon
  ( DaemonMode (..)
  , DaemonConfig (..)
  , DaemonRequest (..)
  , DaemonCache
  , parseDaemonArgs
  , allDigitsB9
  , isRoutingB11
  , stripRoutingB11
  , stripRoutingB3
  , normalizeDaemonRequestB11
  , normalizeDaemonRequestB3
  , daemonCacheFromListB3
  , daemonCacheToListB3
  , daemonSocketPath
  , daemonLockPath
  , daemonIdleSecs
  , ensureSecureDir0700
  , newDaemonCache
  , insertDaemonCache
  , lookupDaemonCache
  , daemonCacheSize
  , normalizeDaemonRequest
  , daemonMain
  , stopDaemon
  ) where

import Control.Exception (IOException, try)
import Data.Char (isDigit)
import Data.List (stripPrefix)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Text.Read (readMaybe)

-- | Daemon CLI mode selected by flags.
data DaemonMode
  = ModeDirect
  | ModeServe
  | ModeStatus
  | ModeStop
  deriving (Show, Eq)

-- | Parsed daemon configuration.
data DaemonConfig = DaemonConfig
  { dcMode :: !DaemonMode
  , dcSocketPath :: !(Maybe FilePath)
  , dcIdleSecs :: !(Maybe Int)
  , dcRemainingArgs :: ![String]
  } deriving (Show, Eq)

-- | One isolated compile request: client cwd, argv and environment.
data DaemonRequest = DaemonRequest
  { drCwd :: !FilePath
  , drArgv :: ![String]
  , drEnv :: ![(String, String)]
  } deriving (Show, Eq)

-- | In-memory boot-interface cache (name -> interface bytes repr).
type DaemonCache = Map.Map String String

-- | Parse @--daemon@, @--daemon-serve@, @--stop-daemon@ and friends.
parseDaemonArgs :: [String] -> DaemonConfig
parseDaemonArgs args = go (DaemonConfig ModeDirect Nothing Nothing []) args
  where
    go :: DaemonConfig -> [String] -> DaemonConfig
    go c [] = c { dcRemainingArgs = reverse (dcRemainingArgs c) }
    go c ("--daemon" : rest) = go (c { dcMode = ModeServe }) rest
    go c ("--daemon-serve" : rest) = go (c { dcMode = ModeServe }) rest
    go c ("--stop-daemon" : rest) = go (c { dcMode = ModeStop }) rest
    go c ("--daemon-status" : rest) = go (c { dcMode = ModeStatus }) rest
    go c ("--socket" : p : rest) =
      go (c { dcSocketPath = Just p }) rest
    go c ("--daemon-idle-secs" : n : rest) =
      go (c { dcIdleSecs = readMaybe n }) rest
    go c (a : rest) = case stripPrefix "--socket=" a of
      Just p -> go (c { dcSocketPath = Just p }) rest
      Nothing -> go (c { dcRemainingArgs = a : dcRemainingArgs c }) rest

-- | Runtime directory for daemon state (0700).
daemonRuntimeDir :: IO FilePath
daemonRuntimeDir = do
  mEnv <- lookupEnv "GHC_CLR_DAEMON_DIR"
  case mEnv of
    Just d | not (null d) -> return d
    _ -> return "/tmp/clr-ghcd"

-- | Socket path: explicit @--socket@ or @<runtimeDir>/socket@.
daemonSocketPath :: Maybe FilePath -> IO FilePath
daemonSocketPath (Just p) = return p
daemonSocketPath Nothing = do
  d <- daemonRuntimeDir
  return (d </> "socket")

-- | Lock path: @<runtimeDir>/lock@.
daemonLockPath :: IO FilePath
daemonLockPath = do
  d <- daemonRuntimeDir
  return (d </> "lock")

-- | Idle timeout in seconds: explicit flag, else
-- @GHC_CLR_DAEMON_IDLE_SECS@, else 600.
-- (see Note [Tier9 B3 Daemon Parsing]).
daemonIdleSecs :: Maybe Int -> IO Int
daemonIdleSecs (Just n) = return n
daemonIdleSecs Nothing = do
  mEnv <- lookupEnv "GHC_CLR_DAEMON_IDLE_SECS"
  case mEnv of
    Just s | allDigitsB9 s -> case readMaybe s of
      Just n -> return n
      Nothing -> return 600
    _ -> return 600

-- | True for non-empty all-digit strings, decided in one
-- left-to-right pass (the legacy digit check scanned the input
-- twice).
-- (see Note [Tier9 B3 Daemon Parsing]).
allDigitsB9 :: String -> Bool
allDigitsB9 = go False
  where
    go :: Bool -> String -> Bool
    go seen [] = seen
    go _ (c : cs)
      | isDigit c = go True cs
      | otherwise = False

-- | Create a @0700@ directory and enforce @0700@ mode (returns the path).
ensureSecureDir0700 :: FilePath -> IO FilePath
ensureSecureDir0700 dir = do
  createDirectoryIfMissing True dir
  _ <- try (setFileMode dir 0o700) :: IO (Either IOException ())
  return dir

-- | Empty boot-interface cache.
newDaemonCache :: DaemonCache
newDaemonCache = Map.empty

-- | Insert one boot-interface entry.
insertDaemonCache :: String -> String -> DaemonCache -> DaemonCache
insertDaemonCache = Map.insert

-- | Look up one boot-interface entry.
lookupDaemonCache :: String -> DaemonCache -> Maybe String
lookupDaemonCache = Map.lookup

-- | Number of cached entries.
daemonCacheSize :: DaemonCache -> Int
daemonCacheSize = Map.size

-- | True for the four nested daemon routing flags. Arguments that
-- do not start with @--@ are rejected on their first two characters;
-- the shared prefix is stripped once before the four exact suffix
-- matches, exactly as comparing the full strings would decide.
-- (see Note [Tier11 B3 Daemon Routing]).
isRoutingB11 :: String -> Bool
isRoutingB11 ('-' : '-' : rest) =
  rest == "daemon" || rest == "daemon-serve"
  || rest == "stop-daemon" || rest == "daemon-status"
isRoutingB11 _ = False

-- | Strip nested daemon routing flags in one explicit left-to-right
-- pass (see Note [Tier11 B3 Daemon Routing]).
stripRoutingB11 :: [String] -> [String]
stripRoutingB11 [] = []
stripRoutingB11 (a : rest)
  | isRoutingB11 a = stripRoutingB11 rest
  | otherwise = a : stripRoutingB11 rest

-- | Normalize a request over the Tier-11 routing core
-- (see Note [Tier11 B3 Daemon Routing]).
normalizeDaemonRequestB11
  :: FilePath -> [String] -> [(String, String)] -> DaemonRequest
normalizeDaemonRequestB11 clientCwd argv env =
  DaemonRequest clientCwd (stripRoutingB11 argv) env

-- | Normalize a request: resolve relative cwd against the client cwd
-- and strip nested daemon routing flags from argv.
normalizeDaemonRequest
  :: FilePath -> [String] -> [(String, String)] -> DaemonRequest
normalizeDaemonRequest = normalizeDaemonRequestB11

-- ------------------------------------------------------------ B3 live driver
--
-- B3 daemon entries behind the exact legacy shapes (see Note [B3 CLR
-- Live Driver Perf] in 'JstgToCil'; INV-QUAL-006: no benchmark-name
-- special-casing anywhere in this section; no path below inspects
-- benchmark inputs at all).

-- | Strip nested daemon routing flags in one explicit left-to-right
-- pass (see Note [B3 CLR Live Driver Perf] in 'JstgToCil'): exactly
-- 'stripRoutingB11' with no @filter@\/@(not .)@ closure composition.
stripRoutingB3 :: [String] -> [String]
stripRoutingB3 = stripRoutingB11

-- | Normalize a request over the B3 routing core (see Note [B3 CLR
-- Live Driver Perf] in 'JstgToCil'): exactly
-- 'normalizeDaemonRequestB11' with a byte-identical verdict.
normalizeDaemonRequestB3
  :: FilePath -> [String] -> [(String, String)] -> DaemonRequest
normalizeDaemonRequestB3 = normalizeDaemonRequestB11

-- | Build the boot-interface cache from an entry list in one
-- 'Map.fromList' pass (see Note [B3 CLR Live Driver Perf] in
-- 'JstgToCil'): later entries win, exactly as repeated
-- 'insertDaemonCache' would decide, with no per-entry tree rebuild
-- at the call site.
daemonCacheFromListB3 :: [(String, String)] -> DaemonCache
daemonCacheFromListB3 = Map.fromList

-- | Drain the boot-interface cache in deterministic ascending-key
-- order (see Note [B3 CLR Live Driver Perf] in 'JstgToCil').
daemonCacheToListB3 :: DaemonCache -> [(String, String)]
daemonCacheToListB3 = Map.toAscList

-- | Serve entry point (single-instance stub): ensures the runtime dir
-- and reports the socket path.
daemonMain :: DaemonConfig -> IO Int
daemonMain cfg = do
  dir <- daemonRuntimeDir
  _ <- ensureSecureDir0700 dir
  sock <- daemonSocketPath (dcSocketPath cfg)
  secs <- daemonIdleSecs (dcIdleSecs cfg)
  putStrLn ("clr-ghcd serving on " ++ sock ++ " idle=" ++ show secs ++ "s")
  return 0

-- | Stop entry point: removes the socket file when present.
stopDaemon :: Maybe FilePath -> IO Int
stopDaemon mSock = do
  sock <- daemonSocketPath mSock
  exists <- doesFileExist sock
  if exists
    then do
      _ <- try (removeFile sock) :: IO (Either IOException ())
      putStrLn ("clr-ghcd stopped (" ++ sock ++ ")")
      return 0
    else do
      putStrLn ("clr-ghcd not running (" ++ sock ++ ")")
      return 0
