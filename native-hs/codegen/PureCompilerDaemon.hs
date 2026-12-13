-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Zero-Python native Haskell/C persistent compiler daemon (@ghcd@)
-- and thin @ghc@ client with warm in-memory boot archive cache (Goal
-- 0034 Stage B, @INV-COMP-006@).
--
-- Communicates over a @0600@ Unix domain socket inside a @0700@
-- UID-verified directory via the curated C11 helpers in
-- @ghcd_posix_ipc.c@, bounds concurrent compile workers with a
-- Haskell 'QSem' pool of @K@ slots, strips nested @-j@/@--jobs@/@-jsem@
-- flags from forwarded @argv@, and reuses a preloaded
-- 'PreloadedBootCache' across compilations without any Python, Java,
-- @javac@ or @jar@ process.
module PureCompilerDaemon
  ( DaemonCliMode (..)
  , DaemonConfig (..)
  , CompilerJobRunner
  , parseDaemonFlags
  , normalizeDaemonArgv
  , stripDaemonFlags
  , resolveClientPath
  , resolveSocketPath
  , resolveDaemonSocketPath
  , defaultDaemonSocketPath
  , defaultTargetDaemonSocketPath
  , defaultDaemonTarget
  , defaultDaemonCompilerId
  , defaultCompilerIdForExe
  , sanitizeSocketComponent
  , maxDaemonTargetLen
  , maxDaemonCompilerIdLen
  , ensureSecureDir
  , shouldUseDaemonByEnv
  , runDaemonServe
  , runDaemonStatus
  , runDaemonStop
  , runDaemonClientCompile
  -- Wave 18 warm artifact cache (W18-2a, INV-COMP-006).
  , JarCache (..)
  , JarCacheEntry (..)
  , jarCacheMaxEntries
  , jarCacheMaxBytes
  , jarCacheKey
  , jarCacheKeyWithExe
  , newJarCache
  , lookupJarCache
  , insertJarCache
  , jarCacheStats
  , jarCacheDiskPath
  , readJarCacheDisk
  , writeJarCacheDisk
  -- Wave 18 persistent Stage-2 worker pool (W18-2a).
  , WorkerPool (..)
  , newWorkerPool
  , withPooledWorker
  , requestWorkerLine
  , closeWorkerPool
  , workerPoolIdleCount
  , resolveStage2WorkerExe
  , stage2WorkerRequest
  -- Compile request/response frame codecs.
  , encodeCompileResp
  , decodeCompileResp
  , daemonSocketWaitAttempts
  , waitForDaemonSocket
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar_
  , newMVar
  , readMVar
  )
import qualified Control.Concurrent.MVar as MVar
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Control.Exception (IOException, bracket_, catch, finally, try)
import Control.Monad (when)
import Data.Bits (shiftL, shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.Char (isDigit, isSpace, toLower)
import Data.List (intercalate, isPrefixOf, isSuffixOf, sort)
import qualified Data.Set as Set
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64, Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, listDirectory, removeFile, renameFile)
import System.Environment (getExecutablePath, getProgName, lookupEnv, setEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), isRelative, takeDirectory)
import System.IO (BufferMode (..), Handle, hClose, hFlush, hGetLine, hPutStr, hPutStrLn, hSetBuffering, stderr, stdout)
import qualified System.Process as Process
import Text.Read (readMaybe)

import ExecutableJarAssembler
  ( PreloadedBootCache (..)
  , preloadBootCache
  )
import JarWriter (decodeNameBytes, encodeUtf8)
-- SHA-256 via the established OS-library wrapper (CommonCrypto on
-- Darwin, OpenSSL elsewhere); no hand-written cryptography. Every
-- build route compiling this module already puts
-- @-inative-hs\/mstg@ on the include path (see the concrete wiring
-- note in the Daemon245 Note below).
import PkgCasHash (sha256, sha256Checked, toHexLower)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): candidate
-- companion-jar enumeration below deduplicated with the quadratic
-- 'nub'. 'nubOrdB3' replaces it with one membership-set pass
-- (O(N log N)) preserving first-occurrence order, so the most
-- client-local candidate still wins. Every other scan on this path
-- tests fixed two-element flag spellings only.
-- See Note [B3 Codegen Atoms Perf].

-- | First-occurrence-wins deduplication: exactly 'Data.List.nub' for
-- 'Ord' elements, in O(N log N) via a membership set.
-- See Note [B3 Codegen Atoms Perf].
nubOrdB3 :: Ord a => [a] -> [a]
nubOrdB3 = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- ------------------------------------------------------------ C11 FFI bindings

foreign import ccall safe "ghcd_getpid"
  c_ghcd_getpid :: IO CInt

foreign import ccall safe "ghcd_geteuid"
  c_ghcd_geteuid :: IO CInt

foreign import ccall safe "ghcd_flock_acquire"
  c_ghcd_flock_acquire :: CString -> IO CInt

foreign import ccall safe "ghcd_flock_try_acquire"
  c_ghcd_flock_try_acquire :: CString -> IO CInt

foreign import ccall safe "ghcd_flock_release"
  c_ghcd_flock_release :: CInt -> IO ()

foreign import ccall safe "ghcd_unix_listen"
  c_ghcd_unix_listen :: CString -> CInt -> IO CInt

foreign import ccall safe "ghcd_unix_accept"
  c_ghcd_unix_accept :: CInt -> CInt -> IO CInt

foreign import ccall safe "ghcd_unix_connect"
  c_ghcd_unix_connect :: CString -> IO CInt

foreign import ccall safe "ghcd_unlink_socket"
  c_ghcd_unlink_socket :: CString -> IO CInt

foreign import ccall safe "ghcd_write_frame"
  c_ghcd_write_frame :: CInt -> Word8 -> Ptr Word8 -> Word32 -> IO CInt

foreign import ccall safe "ghcd_read_frame_header"
  c_ghcd_read_frame_header :: CInt -> Ptr Word8 -> Ptr Word32 -> IO CInt

foreign import ccall safe "ghcd_read_exact"
  c_ghcd_read_exact :: CInt -> Ptr Word8 -> Word32 -> IO CInt

foreign import ccall safe "ghcd_close_fd"
  c_ghcd_close_fd :: CInt -> IO ()

foreign import ccall safe "ghcd_spawn_daemon_detached"
  c_ghcd_spawn_daemon_detached :: CString -> CString -> CString -> CInt -> CInt -> IO CInt

foreign import ccall safe "ghcd_ensure_secure_dir"
  c_ghcd_ensure_secure_dir :: CString -> IO CInt

-- ------------------------------------------------------------ types & config

-- | Selected daemon or client execution mode.
data DaemonCliMode
  = ModeDirectCompile
  | ModeDaemonClient
  | ModeDaemonServe
  | ModeDaemonStatus
  | ModeDaemonStop
  deriving (Show, Eq)

-- | Parsed daemon configuration extracted from command-line flags.
data DaemonConfig = DaemonConfig
  { dcMode :: !DaemonCliMode
  , dcExplicitMode :: !Bool
  , dcSocketPath :: !(Maybe FilePath)
  , dcCores :: !(Maybe Int)
  , dcIdleTimeoutMs :: !(Maybe Int)
  , dcRepoRoot :: !(Maybe FilePath)
  , dcRemainingArgs :: ![String]
  } deriving (Show, Eq)

-- | Callback executing one normalized compiler job inside the daemon:
-- @runner repoRoot (Just bootCache) clientCwd normalizedArgv stdinBytes@
-- returns @(exitCode, stdoutBytes, stderrBytes, usedBootCache)@.
type CompilerJobRunner =
  FilePath
  -> Maybe PreloadedBootCache
  -> FilePath
  -> [String]
  -> BS.ByteString
  -> IO (Int, BS.ByteString, BS.ByteString, Bool)

data DaemonState = DaemonState
  { dsActiveJobs :: !Int
  , dsPeakActiveJobs :: !Int
  , dsCompletedJobs :: !Int
  , dsCacheHits :: !Int
  , dsStopping :: !Bool
  , dsLastActivityNs :: !Word64
  } deriving (Show, Eq)

-- ------------------------------------------------------------ flag parsing & normalization

-- | Strip nested parallelism flags (@-j@, @-j\<N\>@, @--jobs@,
-- @--jobs=\<N\>@, @-jsem \<name\>@, @-jsem=\<name\>@) and daemon
-- routing flags from a forwarded @argv@ so inner compilations remain
-- single-worker inside the daemon's bounded 'QSem' pool (Goal 0034
-- H3).
normalizeDaemonArgv :: [String] -> [String]
normalizeDaemonArgv [] = []
normalizeDaemonArgv ("--daemon" : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ("-daemon" : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ("--no-daemon" : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ("--daemon-serve" : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ("--daemon-status" : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ("--daemon-stop" : rest) = normalizeDaemonArgv rest
-- Slice 2 (ADR 0031): @--eval-cas@ is a direct-compile hot-evaluation mode,
-- never a daemon-routed compile flag.
normalizeDaemonArgv ("--eval-cas" : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ("--socket" : _ : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ["--socket"] = []
normalizeDaemonArgv ("--daemon-cores" : _ : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ["--daemon-cores"] = []
normalizeDaemonArgv ("--idle-timeout-ms" : _ : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ["--idle-timeout-ms"] = []
normalizeDaemonArgv ("-jsem" : _ : rest) = normalizeDaemonArgv rest
normalizeDaemonArgv ("-j" : next : rest)
  | not (null next) && all isDigit next = normalizeDaemonArgv rest
  | otherwise = normalizeDaemonArgv (next : rest)
normalizeDaemonArgv ["-j"] = []
normalizeDaemonArgv ("--jobs" : next : rest)
  | not (null next) && all isDigit next = normalizeDaemonArgv rest
  | otherwise = normalizeDaemonArgv (next : rest)
normalizeDaemonArgv ["--jobs"] = []
normalizeDaemonArgv (arg : rest)
  | "--socket=" `isPrefixOf` arg = normalizeDaemonArgv rest
  | "--daemon-cores=" `isPrefixOf` arg = normalizeDaemonArgv rest
  | "--idle-timeout-ms=" `isPrefixOf` arg = normalizeDaemonArgv rest
  | "-jsem=" `isPrefixOf` arg = normalizeDaemonArgv rest
  | "--jobs=" `isPrefixOf` arg = normalizeDaemonArgv rest
  | "-j" `isPrefixOf` arg && length arg > 2 && all isDigit (drop 2 arg) =
      normalizeDaemonArgv rest
  | otherwise = arg : normalizeDaemonArgv rest

-- | Alias of 'normalizeDaemonArgv' for callers that strip daemon
-- routing flags before forwarding @argv@ to a compile worker.
stripDaemonFlags :: [String] -> [String]
stripDaemonFlags = normalizeDaemonArgv

-- | Extract daemon flags and normalize @-j@/@--jobs@/@-jsem@ flags,
-- returning the 'DaemonConfig' and the remaining compiler arguments.
--
-- Note [HsCodegenCompileSpeed linear argv parsing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Multi-module daemon requests carry hundreds of positional inputs,
-- so 'dcRemainingArgs' accumulates in reverse (one '(:)' per flag)
-- and is reversed exactly once when parsing finishes. Snoc-append
-- ('xs ++ [x]') would re-copy the spine per flag, turning request
-- parsing quadratic in the module count; the reversed accumulator
-- keeps it linear with byte-identical results. The same Note
-- covers 'parseArgs' in @PureCompilerMain@, which accumulates its
-- chronological flag lists the same way.
-- See Note [HsCodegenCompileSpeed linear argv parsing] at
-- 'parseDaemonFlags' and at 'parseArgs' in @PureCompilerMain@.
parseDaemonFlags :: [String] -> Either String DaemonConfig
parseDaemonFlags = fmap finishArgs . go initCfg
  where
    -- See Note [HsCodegenCompileSpeed linear argv parsing].
    finishArgs :: DaemonConfig -> DaemonConfig
    finishArgs cfg = cfg { dcRemainingArgs = reverse (dcRemainingArgs cfg) }
    initCfg = DaemonConfig
      { dcMode = ModeDirectCompile
      , dcExplicitMode = False
      , dcSocketPath = Nothing
      , dcCores = Nothing
      , dcIdleTimeoutMs = Nothing
      , dcRepoRoot = Nothing
      , dcRemainingArgs = []
      }
    parsePosInt :: String -> String -> Either String Int
    parsePosInt flag raw = case readMaybe raw :: Maybe Int of
      Just n | n > 0 -> Right n
      _ -> Left (flag ++ " needs a positive integer: " ++ raw)
    go :: DaemonConfig -> [String] -> Either String DaemonConfig
    go cfg [] = Right cfg
    go cfg ("--daemon" : rest) =
      go (cfg { dcMode = ModeDaemonClient, dcExplicitMode = True }) rest
    go cfg ("-daemon" : rest) =
      go (cfg { dcMode = ModeDaemonServe, dcExplicitMode = True }) rest
    go cfg ("--no-daemon" : rest) =
      go (cfg { dcMode = ModeDirectCompile, dcExplicitMode = True }) rest
    go cfg ("--daemon-serve" : rest) =
      go (cfg { dcMode = ModeDaemonServe, dcExplicitMode = True }) rest
    go cfg ("--daemon-status" : rest) =
      go (cfg { dcMode = ModeDaemonStatus, dcExplicitMode = True }) rest
    go cfg ("--daemon-stop" : rest) =
      go (cfg { dcMode = ModeDaemonStop, dcExplicitMode = True }) rest
    go cfg ("--socket" : path : rest)
      | null path = Left "--socket needs a socket path"
      | otherwise = go (cfg { dcSocketPath = Just path }) rest
    go _ ["--socket"] = Left "--socket needs a socket path"
    go cfg ("--daemon-cores" : raw : rest) = do
      n <- parsePosInt "--daemon-cores" raw
      go (cfg { dcCores = Just n }) rest
    go _ ["--daemon-cores"] = Left "--daemon-cores needs a positive integer"
    go cfg ("--idle-timeout-ms" : raw : rest) = do
      n <- parsePosInt "--idle-timeout-ms" raw
      go (cfg { dcIdleTimeoutMs = Just n }) rest
    go _ ["--idle-timeout-ms"] = Left "--idle-timeout-ms needs a positive integer"
    go cfg ("--repo-root" : dir : rest)
      | null dir = Left "--repo-root needs a directory"
      | otherwise =
          go (cfg
            { dcRepoRoot = Just dir
            -- See Note [HsCodegenCompileSpeed linear argv parsing]:
            -- reversed accumulation, fixed up once by 'finishArgs'.
            , dcRemainingArgs = dir : "--repo-root" : dcRemainingArgs cfg
            }) rest
    go _ ["--repo-root"] = Left "--repo-root needs a directory"
    go cfg ("-jsem" : _ : rest) = go cfg rest
    go _ ["-jsem"] = Left "-jsem needs a semaphore name"
    go cfg ("-j" : next : rest)
      | not (null next) && all isDigit next = go cfg rest
      | otherwise = go cfg (next : rest)
    go cfg ["-j"] = Right cfg
    go cfg ("--jobs" : next : rest)
      | not (null next) && all isDigit next = go cfg rest
      | otherwise = go cfg (next : rest)
    go cfg ["--jobs"] = Right cfg
    go cfg (arg : rest)
      | "--socket=" `isPrefixOf` arg =
          let p = drop (length "--socket=") arg
          in if null p
            then Left "--socket needs a socket path"
            else go (cfg { dcSocketPath = Just p }) rest
      | "--daemon-cores=" `isPrefixOf` arg = do
          n <- parsePosInt "--daemon-cores" (drop (length "--daemon-cores=") arg)
          go (cfg { dcCores = Just n }) rest
      | "--idle-timeout-ms=" `isPrefixOf` arg = do
          n <- parsePosInt "--idle-timeout-ms" (drop (length "--idle-timeout-ms=") arg)
          go (cfg { dcIdleTimeoutMs = Just n }) rest
      | "-jsem=" `isPrefixOf` arg = go cfg rest
      | "--jobs=" `isPrefixOf` arg = go cfg rest
      | "-j" `isPrefixOf` arg && length arg > 2 && all isDigit (drop 2 arg) =
          go cfg rest
      -- See Note [HsCodegenCompileSpeed linear argv parsing]:
      -- reversed accumulation, fixed up once by 'finishArgs'.
      | otherwise = go (cfg { dcRemainingArgs = arg : dcRemainingArgs cfg }) rest

-- | Check environment variables (@GHC_NO_DAEMON@, @GHC_JVM_NO_DAEMON@,
-- @GHC_USE_DAEMON@, @GHC_JVM_USE_DAEMON@) when no explicit daemon mode
-- flag (@--daemon@, @--no-daemon@, @-daemon@, @--daemon-serve@,
-- @--daemon-status@, @--daemon-stop@) was passed on the command line.
-- Explicit mode flags always win over the environment. Otherwise either
-- @GHC_NO_DAEMON@ or @GHC_JVM_NO_DAEMON@ set to a non-empty value other
-- than @"0"@ forces single-process compilation, even when
-- @GHC_USE_DAEMON@\/@GHC_JVM_USE_DAEMON@ opts into the daemon client.
shouldUseDaemonByEnv :: DaemonConfig -> IO Bool
shouldUseDaemonByEnv cfg
  | dcExplicitMode cfg = return (dcMode cfg == ModeDaemonClient)
  | any (`elem` ["--help", "--version"]) (dcRemainingArgs cfg) = return False
  | otherwise = do
      noDaemon1 <- lookupEnv "GHC_NO_DAEMON"
      noDaemon2 <- lookupEnv "GHC_JVM_NO_DAEMON"
      useDaemon1 <- lookupEnv "GHC_USE_DAEMON"
      useDaemon2 <- lookupEnv "GHC_JVM_USE_DAEMON"
      let disabled = isNoDaemon noDaemon1 || isNoDaemon noDaemon2
          enabled = isUseDaemon useDaemon1 || isUseDaemon useDaemon2
      return (enabled && not disabled)
  where
    isNoDaemon :: Maybe String -> Bool
    isNoDaemon Nothing = False
    isNoDaemon (Just s) =
      let t = trim s
      in not (null t) && t /= "0"
    isUseDaemon :: Maybe String -> Bool
    isUseDaemon Nothing = False
    isUseDaemon (Just s) =
      map toLower (trim s) `elem` ["1", "true", "yes", "on"]

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Resolve a relative client path against @clientCwd@.
resolveClientPath :: FilePath -> FilePath -> FilePath
resolveClientPath clientCwd path
  | path == "-" = "-"
  | isRelative path = clientCwd </> path
  | otherwise = path

-- | Legacy default daemon socket path, kept only for backward
-- compatibility with existing callers: new resolutions always prefer
-- the target-scoped 'defaultTargetDaemonSocketPath'.
defaultDaemonSocketPath :: Int -> FilePath
defaultDaemonSocketPath uid = "/tmp/ghc-jvm-ghcd-" ++ show uid </> "ghcd.sock"

-- | Target- and bindist-scoped default daemon socket path, so two
-- ordinary daemons for different targets stay apart:
-- @/tmp/ghc-daemon-\<uid\>/\<target\>/\<compiler-id\>/ghcd.sock@.
defaultTargetDaemonSocketPath :: String -> String -> Int -> FilePath
defaultTargetDaemonSocketPath target compilerId uid =
  "/tmp/ghc-daemon-" ++ show uid </> target </> compilerId </> "ghcd.sock"

-- | Default target used when @GHC_DAEMON_TARGET@ is unset or empty.
defaultDaemonTarget :: String
defaultDaemonTarget = "jvm-unknown-java25"

-- | Fallback compiler id used only when the executable path cannot be
-- resolved for hashing (and @GHC_DAEMON_COMPILER_ID@ is unset).
defaultDaemonCompilerId :: String
defaultDaemonCompilerId = "default"

-- | Maximum sanitized @\<target\>@ length. With a 10-digit uid and a
-- 16-char compiler id, @\<socket\>.daemon.lock@ stays at or below 96
-- bytes: 41 + 10 + 24 + 16 = 91.
maxDaemonTargetLen :: Int
maxDaemonTargetLen = 24

-- | Maximum sanitized @\<compiler-id\>@ length (the default socket
-- routing component is 16 hex chars, leaving headroom for explicit
-- ids; it is a directory name only, never a trust identity).
maxDaemonCompilerIdLen :: Int
maxDaemonCompilerIdLen = 16

-- | Keep only path-safe characters in a socket directory component:
-- ASCII alphanumerics plus @-@, @_@ and @.@. Anything else (including
-- @/@) becomes @_@ so an environment value can never escape its
-- directory level, then the result is bounded to @maxLen@ chars.
-- A cleaned result that is empty or consists solely of dots (@.@,
-- @..@, @...@, ...) would traverse or collapse the socket hierarchy,
-- so it is replaced with @"default"@.
sanitizeSocketComponent :: Int -> String -> String
sanitizeSocketComponent maxLen raw
  | maxLen <= 0 = ""
  | null cleaned || all (== '.') cleaned = "default"
  | otherwise = cleaned
  where
    cleaned = take maxLen (map clean raw)
    clean c
      | isSocketChar c = c
      | otherwise = '_'
    isSocketChar c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '-'
        || c == '_'
        || c == '.'

-- | One lowercase hex digit for a nibble value (total: values past
-- 15 fold through the @. \&. 0xf@ mask in the @where@ clause).
hexDigit :: Word64 -> Char
hexDigit n
  | d < 10 = toEnum (fromEnum '0' + fromIntegral d)
  | otherwise = toEnum (fromEnum 'a' + fromIntegral d - 10)
  where
    d = n .&. 0xf

-- | First 16 lowercase hex chars of a digest: the bounded SOCKET
-- ROUTING component only (see Note [Daemon245 SHA-256
-- loaded-artifact identity]). Rendering the head of a full SHA-256
-- digest keeps the 96-byte socket-lock bound; trusting this prefix
-- as an identity would be truncated trust and is never done: the
-- status handshake and the compile-boundary recheck below always
-- compare the full 64-char digest.
boundedHex16 :: BS.ByteString -> String
boundedHex16 digest =
  concatMap (\b -> [hexDigit (fromIntegral b `shiftR` 4), hexDigit (fromIntegral b)])
    (BS.unpack (BS.take 8 digest))

-- | SHA-256 of a byte string as 64 lowercase hex chars, refusing
-- inputs past the C length domain instead of wrapping.
sha256HexChecked :: BS.ByteString -> Maybe String
sha256HexChecked bs = toHexLower <$> sha256Checked bs

-- | One identity fold line: @\<len\>:\<label\>=\<hex\>@ plus newline,
-- the length-prefixed shape the GhcdMain toolchain fold uses.
shaFoldLine :: String -> String -> Either String BS.ByteString
shaFoldLine label hex =
  case encodeUtf8 (show (length label) ++ ":" ++ label ++ "=" ++ hex ++ "\n") of
    Right bs -> Right bs
    Left _ -> Left "daemon identity refused: unencodable artifact label"

-- | Fold @(label, per-artifact hex digest)@ rows, in the given
-- order, into one full SHA-256 identity (64 lowercase hex chars).
foldShaIdentity :: [(String, String)] -> Either String String
foldShaIdentity rows = do
  frames <- mapM (uncurry shaFoldLine) rows
  Right (toHexLower (sha256 (BS.concat frames)))

-- | Default compiler id for an executable path: the bounded socket
-- routing component (first 16 hex chars of the SHA-256 of its UTF-8
-- bytes), or 'defaultDaemonCompilerId' when the path is empty or
-- unencodable. Routing only; never a trust identity.
defaultCompilerIdForExe :: FilePath -> String
defaultCompilerIdForExe exePath =
  case encodeUtf8 exePath of
    Right bs | not (BS.null bs) -> boundedHex16 (sha256 bs)
    _ -> defaultDaemonCompilerId

-- | Link-schema leg bound into every content-derived compiler id,
-- so a v2-era socket directory never collides with a v3 one.
daemonLinkSchemaTag :: String
daemonLinkSchemaTag = "ghc-jvm-link/3"

-- | Bounded socket-routing component (daemon245): the first 16 hex
-- chars of the SHA-256 over the link-schema tag plus the running
-- executable's BYTES and the bytes of every present companion jar
-- (the compiler and RTS jars 'companionJarCandidates' discovers).
-- This names the socket DIRECTORY only, so the 96-byte socket-lock
-- bound ('maxDaemonCompilerIdLen') still holds; it is never compared
-- as a trust identity. Trust uses the full 64-char identity from
-- 'daemonArtifactIdentity' (status handshake + compile recheck).
-- An unreadable executable keeps the legacy @default@ routing
-- fallback; present companions fold in by content digest and absent
-- ones as a missing marker, so appearance changes the component.
-- @GHC_DAEMON_COMPILER_ID@ is handled by the caller for the socket
-- path component only.
resolveDefaultCompilerId :: IO String
resolveDefaultCompilerId = do
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  case exeResult of
    Left _ -> return defaultDaemonCompilerId
    Right exePath -> do
      exeBytes <- try (BS.readFile exePath) :: IO (Either IOException BS.ByteString)
      case exeBytes of
        Left _ -> return defaultDaemonCompilerId
        Right bs | BS.null bs -> return defaultDaemonCompilerId
        Right bs -> case sha256HexChecked bs of
          Nothing -> return defaultDaemonCompilerId
          Just exeHex -> do
            -- Anchor candidates at the executable, not the process cwd,
            -- so client and server derive the identical component
            -- regardless of where each was launched from.
            let candidates = companionJarCandidates exePath (takeDirectory exePath)
            present <- mapM readCandidate candidates
            let rows = case encodeUtf8 daemonLinkSchemaTag of
                  Right t -> case sha256HexChecked t of
                    Just tagHex -> Just (("link-schema", tagHex) : ("exe", exeHex) : present)
                    Nothing -> Nothing
                  Left _ -> Nothing
            case rows of
              Nothing -> return defaultDaemonCompilerId
              Just rs -> case mapM (uncurry shaFoldLine) rs of
                Left _ -> return defaultDaemonCompilerId
                Right foldLines -> return (boundedHex16 (sha256 (BS.concat foldLines)))
  where
    readCandidate path = do
      r <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      pure (case r of
        Right b -> case sha256HexChecked b of
          Just hex -> ("companion", hex)
          Nothing -> ("companion", "oversized")
        Left _ -> ("companion", "missing"))

{- Note [Daemon245 SHA-256 loaded-artifact identity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The daemon's ONE trust identity is the full 64-char SHA-256 hex
returned by 'daemonArtifactIdentity' over the exact artifact set
this server actually loads:

* the running executable @getExecutablePath@ bytes;
* the boot archive, stored boot links and bcprov jars and the
  loose RTS / native / licenses directory trees that
  @preloadBootCache@ (in @runDaemonServe@) reads from the located
  repo root, in that fixed label order, with directory trees
  expanded to every regular file by ascending unix-relative path
  (so adding, removing, renaming or editing any loose RTS or
  validator class changes the identity; the bcprov jar bytes cover
  the validator classes packaged inside it);
* the @GHC_JVM_STAGE2_WORKER_EXE@ binary, when that variable
  resolves to a path, folded last as @stage2-worker@. Unset folds
  no row, so the identity is byte-identical to the workerless
  fold (existing compatibility); a configured but unreadable
  worker refuses the identity fail-closed, exactly like an
  unreadable preload artifact.

Each artifact folds in as a length-prefixed @(label, sha256hex)@
line ('shaFoldLine'); the outer fold is again SHA-256. Hashing goes
through 'PkgCasHash.sha256'/'sha256Checked' (OS CommonCrypto on
Darwin, OpenSSL @SHA256@ elsewhere): established library crypto, no
hand-written implementation, and no truncated digest is ever
compared for trust (the 16-char socket directory component from
'resolveDefaultCompilerId' is routing only).

Lifecycle (INV-COMP-008): 'runDaemonServe' captures the identity
ONCE at startup (synchronously, before listen, so status can answer
with the retained value during preload) and retains it in an
@IORef@ for the process life. Every compile request recomputes the
identity over the SAME captured repo artifact set and refuses
(rc 1 frame, no jar-cache lookup, no runner call) on any drift or
unreadable artifact; the retained value is NEVER rewritten, so a
replaced binary or edited class on disk can never reseal the
resident cache under the new identity while the old process keeps
serving old loaded code. Recovery is a daemon restart. The warm
worker pool additionally captures the worker file's SHA-256 pin
at pool creation ('contentPinOfFile', retained in the pool) and
rehashes it before spawning a new worker process, refusing the
spawn on drift, so a replacement binary on disk is never
dispatched into the pool (resident workers are the already
spawned pinned image, and the compile-boundary recheck
above refuses whole compiles once the file drifts). The thin
client recomputes the same identity from its located repo root and
refuses before compiling when the serving daemon's status
@compiler_id@ differs in any character. An unreadable startup
artifact retains @Left@, which status reports as @unavailable@ and
every compile refuses.

Concrete wiring need: 'PkgCasHash' lives in @native-hs\/mstg@, so
every @ghc --make@ invocation that compiles this module must carry
@-inative-hs\/mstg@ (both current routes -- the
@jvm-unknown-java25-ghc@ build via @PureCompilerMain.hs@ and the
@classfile-writer-check@ build, Makefile @native-classfile-writer-check-build@,
plus the w180 probe -- already do). @PkgCasFormat@ (its only
in-tree dependency) needs only @base@\/@bytestring@. No Makefile
change is needed for those routes; any NEW route compiling
@PureCompilerDaemon.hs@ must add the include or the import fails.
See Note [Daemon245 SHA-256 loaded-artifact identity].
-}

-- | File artifacts this daemon preloads, in identity fold order.
-- The executable is folded first by 'daemonArtifactIdentity'; these
-- follow it. Paths mirror the @preloadBootCache@ call in
-- 'runDaemonServe' exactly, so the identity covers what is loaded,
-- not guessed companion locations.
daemonPreloadFiles :: FilePath -> [(String, FilePath)]
daemonPreloadFiles repo =
  [ ("boot-archive", repo </> ".build/boot-archive/boot-archive.jar")
  , ("boot-links-stored", repo </> ".build/boot-archive/boot-links-stored.jar")
  , ("bcprov", repo </> ".build/deps/bcprov-jdk18on-1.83.jar")
  ]

-- | Directory artifacts this daemon preloads, in identity fold
-- order, expanded by 'walkRelFiles'.
daemonPreloadDirs :: FilePath -> [(String, FilePath)]
daemonPreloadDirs repo =
  [ ("rts", repo </> ".build/jvm/rts")
  , ("native", repo </> ".build/boot-archive/native")
  , ("licenses", repo </> ".build/boot-archive/licenses")
  ]

refuseIdentity :: String -> Either String a
refuseIdentity why = Left ("daemon identity refused: " ++ why)

-- | Read one artifact file to its SHA-256 hex digest. Unreadable or
-- oversized artifacts refuse fail-closed; there is no placeholder
-- digest.
readArtifactHex :: String -> FilePath -> IO (Either String (String, String))
readArtifactHex label path = do
  r <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case r of
    Left _ -> return (refuseIdentity ("unreadable toolchain artifact " ++ label ++ " (" ++ path ++ ")"))
    Right bs -> case sha256HexChecked bs of
      Nothing -> return (refuseIdentity ("toolchain artifact exceeds SHA-256 length domain " ++ label))
      Just hex -> return (Right (label, hex))

-- | Every regular file under a directory as ascending
-- unix-relative paths ('/'-separated), mirroring the ordering
-- contract of @ExecutableJarAssembler.walkDir@. A missing directory,
-- an unlistable level, or a non-regular entry refuses fail-closed.
walkRelFiles :: FilePath -> FilePath -> IO (Either String [FilePath])
walkRelFiles root rel = do
  let dir = if null rel then root else root </> rel
  namesResult <- try (listDirectory dir) :: IO (Either IOException [FilePath])
  case namesResult of
    Left err -> return (refuseIdentity ("cannot list toolchain directory " ++ dir ++ ": " ++ show err))
    Right names -> go (sort names) []
  where
    go [] acc = return (Right (sort acc))
    go (name : rest) acc = do
      let relPath = if null rel then name else rel </> name
          full = root </> relPath
      isDir <- doesDirectoryExist full
      isFile <- doesFileExist full
      case (isDir, isFile) of
        (True, _) -> do
          sub <- walkRelFiles root relPath
          case sub of
            Left why -> return (Left why)
            Right rows -> go rest (rows ++ acc)
        (_, True) -> go rest (relPath : acc)
        _ -> return (refuseIdentity ("non-regular toolchain entry " ++ full))

-- | Expand one directory artifact to @(label\/relative-path, hex)@
-- rows in ascending relative-path order. Directory MEMBERSHIP is
-- part of the identity: an added or removed file changes the rows
-- even when every surviving file is byte-identical.
readDirArtifactHex :: String -> FilePath -> IO (Either String [(String, String)])
readDirArtifactHex label dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then return (refuseIdentity ("unreadable toolchain artifact " ++ label ++ " directory (" ++ dir ++ ")"))
    else do
      relsResult <- walkRelFiles dir ""
      case relsResult of
        Left why -> return (Left why)
        Right rels -> sequence <$> mapM readOne rels
  where
    readOne rel = readArtifactHex (label ++ "/" ++ rel) (dir </> rel)

-- | The identity row for the configured Stage-2 worker executable
-- (@stage2-worker@, the same label 'jarCacheKeyWithExe' folds):
-- @Right Nothing@ when @GHC_JVM_STAGE2_WORKER_EXE@ is unset or
-- blank, so the workerless fold is unchanged; @Right (Just row)@
-- with the file's full SHA-256 hex when set and readable; @Left@
-- (fail-closed, never a placeholder digest) when set but
-- unreadable or oversized. Bare path resolution goes through
-- 'resolveStage2WorkerExe', the one env reader the pool uses, so
-- identity and dispatch pin the same resolved path.
stage2WorkerIdentityRow :: IO (Either String (Maybe (String, String)))
stage2WorkerIdentityRow = do
  mWorker <- resolveStage2WorkerExe
  case mWorker of
    Nothing -> return (Right Nothing)
    Just path -> fmap Just <$> readArtifactHex "stage2-worker" path

-- | The daemon's one SHA-256 trust identity over the actual loaded
-- artifact set for a located repo root (see Note [Daemon245
-- SHA-256 loaded-artifact identity]), plus the configured
-- Stage-2 worker row folded last when set. Pure file reading plus
-- 'PkgCasHash' digests; any unreadable artifact is @Left@.
daemonArtifactIdentity :: FilePath -> IO (Either String String)
daemonArtifactIdentity repo = do
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  case exeResult of
    Left _ -> return (refuseIdentity "unreadable executable (SHA-256 unavailable)")
    Right exePath -> do
      exeBytes <- try (BS.readFile exePath) :: IO (Either IOException BS.ByteString)
      case exeBytes of
        Left _ -> return (refuseIdentity "unreadable executable (SHA-256 unavailable)")
        Right bs | BS.null bs -> return (refuseIdentity "empty executable (SHA-256 unavailable)")
        Right bs -> case sha256HexChecked bs of
          Nothing -> return (refuseIdentity "executable exceeds SHA-256 length domain")
          Just exeHex -> do
            filesResult <- mapM (uncurry readArtifactHex) (daemonPreloadFiles repo)
            case sequence filesResult of
              Left why -> return (Left why)
              Right fileRows -> do
                dirsResult <- mapM (uncurry readDirArtifactHex) (daemonPreloadDirs repo)
                case sequence dirsResult of
                  Left why -> return (Left why)
                  Right dirRows -> do
                    workerResult <- stage2WorkerIdentityRow
                    case workerResult of
                      Left why -> return (Left why)
                      Right Nothing ->
                        return (foldShaIdentity (("exe", exeHex) : fileRows ++ concat dirRows))
                      Right (Just workerRow) ->
                        return (foldShaIdentity (("exe", exeHex) : fileRows ++ concat dirRows ++ [workerRow]))

-- | The default daemon target for the current bindist: vanilla keeps
-- 'defaultDaemonTarget', while a @jvm-unknown-java25-graal-ghc@ or
-- @jvm-unknown-java25-prof-ghc@ program name selects a distinct
-- target so bindists use distinct daemon sockets.
resolveDefaultTarget :: IO String
resolveDefaultTarget = do
  progResult <- try getProgName :: IO (Either IOException String)
  case progResult of
    Right prog
      | "java25-graal" `isInfixOf` map toLower prog -> return "jvm-unknown-java25-graal"
      | "java25-prof" `isInfixOf` map toLower prog -> return "jvm-unknown-java25-prof"
      | otherwise -> return defaultDaemonTarget
    _ -> return defaultDaemonTarget
  where
    isInfixOf :: String -> String -> Bool
    isInfixOf needle haystack = any (needle `isPrefixOf`) (tails haystack)
    tails :: [a] -> [[a]]
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

-- | Ensure the socket's parent directory hierarchy exists with @0700@
-- uid-owned directories, creating missing ancestors (see
-- @ghcd_ensure_secure_dir@). Returns 'True' on success.
ensureSecureDir :: FilePath -> IO Bool
ensureSecureDir dir = withCString dir (\cs -> (== 0) <$> c_ghcd_ensure_secure_dir cs)

-- | Resolve the Unix socket path (@UNIFIED-DESIGN.md@ §4): explicit
-- @--socket@ wins, followed by @GHC_DAEMON_SOCKET@ (non-empty), then
-- @GHC_JVM_DAEMON_SOCKET@ (non-empty, backward-compatible alias), then
-- the target-scoped default 'defaultTargetDaemonSocketPath' with
-- @\<target\>@ from @GHC_DAEMON_TARGET@ (default
-- 'defaultDaemonTarget') and @\<compiler-id\>@ from
-- @GHC_DAEMON_COMPILER_ID@ (default: bounded 16-hex routing
-- component of the SHA-256 over the executable and companion-jar
-- CONTENTS plus the link-schema tag; see
-- 'resolveDefaultCompilerId'). Both components are sanitized and bounded
-- so @\<socket\>.daemon.lock@ is always at most 96 bytes long. The
-- routing component is a directory name only; the trust identity
-- compared at status and compile time is the full SHA-256 from
-- 'daemonArtifactIdentity'.
resolveDaemonSocketPath :: Maybe FilePath -> IO FilePath
resolveDaemonSocketPath (Just path) = return path
resolveDaemonSocketPath Nothing = do
  daemonSock <- lookupEnv "GHC_DAEMON_SOCKET"
  case daemonSock of
    Just p | not (null (trim p)) -> return (trim p)
    _ -> do
      jvmSock <- lookupEnv "GHC_JVM_DAEMON_SOCKET"
      case jvmSock of
        Just p | not (null (trim p)) -> return (trim p)
        _ -> do
          targetEnv <- lookupEnv "GHC_DAEMON_TARGET"
          cidEnv <- lookupEnv "GHC_DAEMON_COMPILER_ID"
          uid <- c_ghcd_geteuid
          exeCid <- resolveDefaultCompilerId
          defTarget <- resolveDefaultTarget
          let rawT = maybe "" trim targetEnv
              rawC = maybe "" trim cidEnv
              t | null rawT = sanitizeSocketComponent maxDaemonTargetLen defTarget
                | otherwise = sanitizeSocketComponent maxDaemonTargetLen rawT
              c | null rawC = exeCid
                | otherwise = sanitizeSocketComponent maxDaemonCompilerIdLen rawC
              uidInt = fromIntegral uid :: Int
          return (defaultTargetDaemonSocketPath t c uidInt)

-- | Resolve the Unix socket path: @--socket@ wins, followed by
-- @GHC_DAEMON_SOCKET@, then @GHC_JVM_DAEMON_SOCKET@, defaulting to the
-- target-scoped @/tmp/ghc-daemon-\<uid\>/\<target\>/\<compiler-id\>/ghcd.sock@.
resolveSocketPath :: Maybe FilePath -> IO FilePath
resolveSocketPath = resolveDaemonSocketPath

resolveCores :: Maybe Int -> IO Int
resolveCores (Just n) = return (max 1 n)
resolveCores Nothing = do
  envCores <- lookupEnv "GHC_JVM_DAEMON_CORES"
  case envCores >>= readMaybe . trim of
    Just n | n > 0 -> return n
    _ -> return 4

resolveIdleTimeoutMs :: Maybe Int -> IO Int
resolveIdleTimeoutMs (Just ms) = return (max 100 ms)
resolveIdleTimeoutMs Nothing = do
  envIdle <- lookupEnv "GHC_JVM_DAEMON_IDLE_MS"
  case envIdle >>= readMaybe . trim of
    Just ms | ms > 0 -> return ms
    _ -> return 60000

-- ------------------------------------------------------------ binary framing

tagCompileReq :: Word8
tagCompileReq = 1

tagStatusReq :: Word8
tagStatusReq = 2

tagStopReq :: Word8
tagStopReq = 3

tagCompileResp :: Word8
tagCompileResp = 101

tagStatusResp :: Word8
tagStatusResp = 102

tagStopResp :: Word8
tagStopResp = 103

maxFramePayloadBytes :: Word32
maxFramePayloadBytes = 256 * 1024 * 1024

putU32 :: Word32 -> BS.ByteString
putU32 w = BS.pack
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

getU32 :: BS.ByteString -> Either String (Word32, BS.ByteString)
getU32 bs
  | BS.length bs < 4 = Left "truncated u32 in daemon frame"
  | otherwise =
      let b0 = fromIntegral (BS.index bs 0) :: Word32
          b1 = fromIntegral (BS.index bs 1) :: Word32
          b2 = fromIntegral (BS.index bs 2) :: Word32
          b3 = fromIntegral (BS.index bs 3) :: Word32
          val = (b0 `shiftL` 24) + (b1 `shiftL` 16) + (b2 `shiftL` 8) + b3
      in Right (val, BS.drop 4 bs)

putBytesChunk :: BS.ByteString -> BS.ByteString
putBytesChunk bs = putU32 (fromIntegral (BS.length bs)) <> bs

getBytesChunk :: BS.ByteString -> Either String (BS.ByteString, BS.ByteString)
getBytesChunk bs = do
  (len, rest) <- getU32 bs
  let n = fromIntegral len :: Int
  if n < 0 || BS.length rest < n
    then Left "truncated byte chunk in daemon frame"
    else Right (BS.take n rest, BS.drop n rest)

putStrChunk :: String -> Either String BS.ByteString
putStrChunk s = do
  utf8 <- encodeUtf8 s
  Right (putBytesChunk utf8)

getStrChunk :: BS.ByteString -> Either String (String, BS.ByteString)
getStrChunk bs = do
  (raw, rest) <- getBytesChunk bs
  str <- decodeNameBytes raw
  Right (str, rest)

encodeCompileReq :: FilePath -> [String] -> BS.ByteString -> Either String BS.ByteString
encodeCompileReq cwd argv stdinBytes = do
  cwdChunk <- putStrChunk cwd
  argChunks <- mapM putStrChunk argv
  let countHdr = putU32 (fromIntegral (length argv))
  Right (countHdr <> cwdChunk <> BS.concat argChunks <> putBytesChunk stdinBytes)

decodeCompileReq :: BS.ByteString -> Either String (FilePath, [String], BS.ByteString)
decodeCompileReq bs0 = do
  (argcW, bs1) <- getU32 bs0
  let argc = fromIntegral argcW :: Int
  if argc < 0 || argc > 65536
    then Left "invalid argc in compile request"
    else do
      (cwd, bs2) <- getStrChunk bs1
      (argv, bs3) <- decodeArgs argc bs2
      (stdinBytes, bs4) <- getBytesChunk bs3
      if not (BS.null bs4)
        then Left "trailing bytes in compile request"
        else Right (cwd, argv, stdinBytes)
  where
    decodeArgs :: Int -> BS.ByteString -> Either String ([String], BS.ByteString)
    decodeArgs 0 rest = Right ([], rest)
    decodeArgs k rest = do
      (arg, rest1) <- getStrChunk rest
      (more, rest2) <- decodeArgs (k - 1) rest1
      Right (arg : more, rest2)

encodeCompileResp :: Int -> BS.ByteString -> BS.ByteString -> BS.ByteString
encodeCompileResp code outBytes errBytes =
  let codeW = fromIntegral (max 0 code) :: Word32
  in putU32 codeW <> putBytesChunk outBytes <> putBytesChunk errBytes

decodeCompileResp :: BS.ByteString -> Either String (Int, BS.ByteString, BS.ByteString)
decodeCompileResp bs0 = do
  (codeW, bs1) <- getU32 bs0
  (outBytes, bs2) <- getBytesChunk bs1
  (errBytes, bs3) <- getBytesChunk bs2
  if not (BS.null bs3)
    then Left "trailing bytes in compile response"
    else Right (fromIntegral codeW, outBytes, errBytes)

-- ------------------------------------------------------------ warm artifact cache
--
-- Wave 18 Track W18-2a: a bounded, content-addressed in-memory + disk
-- @.jstg -> .jar@ module artifact cache across @ghcd@ requests. Keys
-- are full SHA-256 digests (64 lowercase hex chars, via the
-- established 'PkgCasHash' OS-library wrapper) folded over
-- @(compilerId, clientCwd, normalized argv, stdin bytes)@
-- plus the toolchain and input file state (see 'jarCacheKey'): a hit
-- fires only when the effective codegen-relevant flags and input bytes
-- match identically, and per-request @cwd@ is part of the key so strict
-- @cwd@ isolation holds (a different working directory never observes
-- another request's bytes). The cache is bounded to 'jarCacheMaxEntries'
-- entries \/ 'jarCacheMaxBytes' bytes with oldest-first eviction; an
-- entry larger than the whole budget is dropped instead of evicting
-- everything. Memory hits serve in microseconds (one 'MVar' read);
-- disk is a best-effort second level under the daemon socket
-- directory, pruned when its key leaves the memory index.

-- | Maximum cached module artifacts (LRU-evicted past this count).
jarCacheMaxEntries :: Int
jarCacheMaxEntries = 256

-- | Maximum total cached bytes (LRU-evicted past this budget).
jarCacheMaxBytes :: Int
jarCacheMaxBytes = 128 * 1024 * 1024

-- | Content key for one compile request: a full SHA-256 digest
-- (64 lowercase hex chars) over the request identity
-- @(compilerId, clientCwd, normalized argv, stdin bytes)@ plus the
-- toolchain and input file state, each leg folded as a
-- length-prefixed @(label, sha256hex)@ line ('shaFoldLine'). In the
-- daemon the @compilerId@ leg is the retained full loaded-artifact
-- identity, and the compile boundary rechecks that identity before
-- any lookup, so a stale entry can never be served after drift.
--
-- Beyond the request identity, the key folds in:
--
--   * the compiler executable binary on disk (see 'jarCacheKeyWithExe'),
--   * the @GHC_JVM_STAGE2_WORKER_EXE@ binary on disk (when set),
--   * the companion @.build\/jvm\/ghc-jvm-compiler.jar@ and
--     @.build\/jvm\/ghc-jvm-rts.jar@ files (when present relative to
--     the compiler executable or the client working directory),
--   * the SHA-256 content digest of every @.jstg@ input file named in
--     @argv@, resolved against @clientCwd@.
--
-- Toolchain binaries fold in as full CONTENT digests
-- ('hashToolchainFileSha', daemon239): a same-stat rebuild or
-- replacement changes the key. Request inputs are small, so they
-- fold in as full content digests: editing a @.jstg@ file at the
-- same path immediately produces a new key even if its stat were
-- preserved. Missing\/unreadable files fold in as stable markers,
-- so the key stays total and never throws.
jarCacheKey :: String -> FilePath -> [String] -> BS.ByteString -> IO String
jarCacheKey compilerId clientCwd argv stdinBytes = do
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  jarCacheKeyWithExe (either (const "") id exeResult) compilerId clientCwd argv stdinBytes

-- | One text leg of a cache key: present values fold as their
-- SHA-256 hex; unencodable or oversized values fold as a marker
-- carrying only their character length.
textKeyFold :: String -> String -> (String, String)
textKeyFold label raw =
  case encodeUtf8 raw of
    Right bs -> case sha256HexChecked bs of
      Just hex -> (label, hex)
      Nothing -> (label, "oversized:" ++ show (length raw))
    Left _ -> (label, "unencodable:" ++ show (length raw))

-- | 'jarCacheKey' with an explicit compiler executable path: the
-- daemon passes its resolved 'getExecutablePath', while tests pass a
-- scratch file to prove same-path toolchain edits change the key.
jarCacheKeyWithExe :: FilePath -> String -> FilePath -> [String] -> BS.ByteString -> IO String
jarCacheKeyWithExe exePath compilerId clientCwd argv stdinBytes = do
  exeFold <- hashToolchainFileSha "exe" exePath
  workerFold <- do
    mWorker <- lookupEnv "GHC_JVM_STAGE2_WORKER_EXE"
    case mWorker of
      Just p | not (null (trim p)) -> hashToolchainFileSha "stage2-worker" (trim p)
      _ -> return ("stage2-worker", "missing")
  jarFolds <- mapM (hashToolchainFileSha "companion") (companionJarCandidates exePath clientCwd)
  inputFolds <- mapM hashJstgInputSha [resolveClientPath clientCwd a | a <- argv, isJstgInput a]
  let stdinFold = case sha256HexChecked stdinBytes of
        Just hex -> ("stdin", hex)
        Nothing -> ("stdin", "oversized")
      folds = [ textKeyFold "compiler-id" compilerId
              , textKeyFold "cwd" clientCwd
              , textKeyFold "argv" (unlines argv)
              , stdinFold
              , exeFold
              , workerFold
              ] ++ jarFolds ++ inputFolds
      foldsText = concatMap (\(label, hex) -> label ++ "=" ++ hex ++ "\n") folds
  case foldShaIdentity folds of
    Right key -> return key
    -- Fold labels and hex legs are ASCII by construction; this
    -- fallback is unreachable in practice and stays total: the
    -- digest of the concatenated fold text (markers included)
    -- still keys the cache deterministically.
    Left _ -> return (toHexLower (sha256 (case encodeUtf8 foldsText of
      Right b -> b
      Left _ -> BS.empty)))

-- | A @.jstg@ document contributes its SHA-256 content digest; a
-- missing or unreadable input contributes a stable missing marker
-- instead (position in @argv@ order distinguishes inputs).
hashJstgInputSha :: FilePath -> IO (String, String)
hashJstgInputSha path = do
  contentResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case contentResult of
    Right bs -> case sha256HexChecked bs of
      Just hex -> return ("input", hex)
      Nothing -> return ("input", "oversized")
    Left _ -> return ("input", "missing")

-- | A toolchain binary contributes its SHA-256 CONTENT digest
-- (daemon239): an @(mtime, size)@ stat lets a replaced binary
-- forged to the same stat keep hitting stale jar-cache entries. A
-- missing or unreadable path contributes a stable missing marker
-- instead. Both @""@ and absent files map to markers, so this
-- never throws.
hashToolchainFileSha :: String -> FilePath -> IO (String, String)
hashToolchainFileSha label path
  | null path = return (label, "missing")
  | otherwise = do
      contentResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case contentResult of
        Right bs -> case sha256HexChecked bs of
          Just hex -> return (label, hex)
          Nothing -> return (label, "oversized")
        Left _ -> return (label, "missing")

-- | Candidate companion jars, most client-local first: every entry
-- folds into the key (present as a stat, absent as a marker), so a jar
-- appearing, disappearing, or being rebuilt changes the key.
companionJarCandidates :: FilePath -> FilePath -> [FilePath]
companionJarCandidates exePath clientCwd =
  -- See Note [B3 Codegen Atoms Perf].
  nubOrdB3 ([clientCwd </> rel | rel <- rels] ++ [dir </> rel | dir <- exeAncestors, rel <- rels])
  where
    rels =
      [ ".build/jvm/ghc-jvm-compiler.jar"
      , ".build/jvm/ghc-jvm-rts.jar"
      ]
    exeAncestors = take 3 (iterate takeDirectory (takeDirectory exePath))

-- | True for @.jstg@ document inputs (shared with 'stage2WorkerRequest').
isJstgInput :: FilePath -> Bool
isJstgInput p = ".jstg.json" `isSuffixOf` p || ".jstg" `isSuffixOf` p

-- | One cached successful compilation: exit code plus the response
-- payloads, with the last-use timestamp for LRU eviction.
data JarCacheEntry = JarCacheEntry
  { jceCode :: !Int
  , jceOut :: !BS.ByteString
  , jceErr :: !BS.ByteString
  , jceUsedNs :: !Word64
  } deriving (Show)

-- | The bounded cache index plus an optional disk spill directory.
data JarCache = JarCache
  { jcEntries :: !(Map.Map String JarCacheEntry)
  , jcBytes :: !Int
  , jcHits :: !Int
  , jcDiskDir :: !(Maybe FilePath)
  }

-- | An empty cache, optionally backed by a disk spill directory.
newJarCache :: Maybe FilePath -> IO (MVar JarCache)
newJarCache diskDir = newMVar JarCache
  { jcEntries = Map.empty
  , jcBytes = 0
  , jcHits = 0
  , jcDiskDir = diskDir
  }

-- | Cache statistics: @(entries, bytes, hits)@.
jarCacheStats :: MVar JarCache -> IO (Int, Int, Int)
jarCacheStats cacheVar = do
  cache <- readMVar cacheVar
  return (Map.size (jcEntries cache), jcBytes cache, jcHits cache)

-- | Disk path for one key. Keys are 64 hex digits, so the name is
-- path-safe by construction.
jarCacheDiskPath :: FilePath -> String -> FilePath
jarCacheDiskPath dir key = dir </> ("w18-" ++ key ++ ".jarresp")

-- | Read one disk entry. Any failure (missing file, corrupt bytes)
-- is 'Nothing': the caller falls through to a fresh compilation.
readJarCacheDisk :: FilePath -> String -> IO (Maybe (Int, BS.ByteString, BS.ByteString))
readJarCacheDisk dir key = do
  let path = jarCacheDiskPath dir key
  exists <- doesFileExist path
  if not exists
    then return Nothing
    else do
      raw <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case raw of
        Left _ -> return Nothing
        Right bs -> return (parseDiskEntry bs)
  where
    parseDiskEntry :: BS.ByteString -> Maybe (Int, BS.ByteString, BS.ByteString)
    parseDiskEntry bs0 = case getU32 bs0 of
      Left _ -> Nothing
      Right (codeW, bs1) -> case getBytesChunk bs1 of
        Left _ -> Nothing
        Right (outBs, bs2) -> case getBytesChunk bs2 of
          Left _ -> Nothing
          Right (errBs, rest)
            | BS.null rest -> Just (fromIntegral codeW, outBs, errBs)
            | otherwise -> Nothing

-- | Write one disk entry atomically (temporary file plus rename).
-- Any failure is swallowed: disk is best-effort only.
writeJarCacheDisk :: FilePath -> String -> Int -> BS.ByteString -> BS.ByteString -> IO ()
writeJarCacheDisk dir key code outBs errBs = do
  res <- try go :: IO (Either IOException ())
  case res of
    Left _ -> return ()
    Right () -> return ()
  where
    go :: IO ()
    go = do
      createDirectoryIfMissing True dir
      let path = jarCacheDiskPath dir key
          tmp = path ++ ".tmp"
          payload = putU32 (fromIntegral (max 0 code)) <> putBytesChunk outBs <> putBytesChunk errBs
      BS.writeFile tmp payload
      renameFile tmp path

-- | Look up one key. Memory hits bump recency and the hit counter;
-- disk hits are re-admitted to memory (bounded) and returned.
lookupJarCache :: MVar JarCache -> String -> IO (Maybe (Int, BS.ByteString, BS.ByteString))
lookupJarCache cacheVar key = MVar.modifyMVar cacheVar $ \cache ->
  case Map.lookup key (jcEntries cache) of
    Just entry -> do
      now <- getMonotonicTimeNSec
      let entry1 = entry { jceUsedNs = now }
          cache1 = cache
            { jcEntries = Map.insert key entry1 (jcEntries cache)
            , jcHits = jcHits cache + 1
            }
      return (cache1, Just (jceCode entry, jceOut entry, jceErr entry))
    Nothing -> case jcDiskDir cache of
      Nothing -> return (cache, Nothing)
      Just dir -> do
        diskHit <- readJarCacheDisk dir key
        case diskHit of
          Nothing -> return (cache, Nothing)
          Just triple@(code, outBs, errBs) -> do
            now <- getMonotonicTimeNSec
            let (entries1, bytes1) = insertBounded key
                  (JarCacheEntry code outBs errBs now)
                  (jcEntries cache) (jcBytes cache)
                cache1 = cache
                  { jcEntries = entries1
                  , jcBytes = bytes1
                  , jcHits = jcHits cache + 1
                  }
            return (cache1, Just triple)

-- | Insert one successful compilation. Entries larger than the whole
-- budget are dropped; otherwise the entry lands and the oldest
-- entries leave until both bounds hold. Evicted disk files are
-- removed best-effort.
insertJarCache :: MVar JarCache -> String -> Int -> BS.ByteString -> BS.ByteString -> IO ()
insertJarCache cacheVar key code outBs errBs = modifyMVar_ cacheVar $ \cache -> do
  now <- getMonotonicTimeNSec
  let entrySize = BS.length outBs + BS.length errBs
  if entrySize > jarCacheMaxBytes
    then return cache
    else do
      let (entries1, bytes1, evicted) = insertEvict key
            (JarCacheEntry code outBs errBs now)
            (jcEntries cache) (jcBytes cache)
      case jcDiskDir cache of
        Nothing -> return ()
        Just dir -> do
          writeJarCacheDisk dir key code outBs errBs
          mapM_ (removeDiskEntry dir) evicted
      return cache { jcEntries = entries1, jcBytes = bytes1 }
  where
    removeDiskEntry :: FilePath -> String -> IO ()
    removeDiskEntry dir evictedKey = do
      res <- try (do
        let path = jarCacheDiskPath dir evictedKey
        exists <- doesFileExist path
        when exists (removeFile path)) :: IO (Either IOException ())
      case res of
        Left _ -> return ()
        Right () -> return ()

-- | Bounded insert used by the disk-hit path (no disk writes: the
-- bytes are already on disk). Returns the updated index and budget.
insertBounded :: String -> JarCacheEntry
  -> Map.Map String JarCacheEntry -> Int
  -> (Map.Map String JarCacheEntry, Int)
insertBounded key entry entries bytes =
  let oldSize = maybe 0 entryBytes (Map.lookup key entries)
      entries1 = Map.insert key entry entries
      bytes1 = bytes - oldSize + entryBytes entry
  in evictToBounds entries1 bytes1
  where
    entryBytes e = BS.length (jceOut e) + BS.length (jceErr e)
    evictToBounds es bs
      | Map.size es <= jarCacheMaxEntries && bs <= jarCacheMaxBytes = (es, bs)
      | otherwise = case oldestKey es of
          Nothing -> (es, bs)
          Just victim ->
            let es1 = Map.delete victim es
                bs1 = bs - maybe 0 entryBytes (Map.lookup victim es)
            in evictToBounds es1 bs1
    oldestKey es
      | Map.null es = Nothing
      | otherwise =
          let (k0, e0) = Map.findMin es
              (best, _) = Map.foldlWithKey' pick (k0, jceUsedNs e0) es
          in Just best
      where
        pick (_, bt) k e
          | jceUsedNs e < bt = (k, jceUsedNs e)
          | otherwise = (k, bt)

-- | Bounded insert with eviction reporting for the memory path.
insertEvict :: String -> JarCacheEntry
  -> Map.Map String JarCacheEntry -> Int
  -> (Map.Map String JarCacheEntry, Int, [String])
insertEvict key entry entries bytes =
  let oldSize = maybe 0 entryBytes (Map.lookup key entries)
      entries1 = Map.insert key entry entries
      bytes1 = bytes - oldSize + entryBytes entry
  in evictToBounds entries1 bytes1 []
  where
    entryBytes e = BS.length (jceOut e) + BS.length (jceErr e)
    evictToBounds es bs evicted
      | Map.size es <= jarCacheMaxEntries && bs <= jarCacheMaxBytes = (es, bs, evicted)
      | otherwise = case oldestKey es of
          Nothing -> (es, bs, evicted)
          Just victim ->
            let es1 = Map.delete victim es
                bs1 = bs - maybe 0 entryBytes (Map.lookup victim es)
            in evictToBounds es1 bs1 (victim : evicted)
    oldestKey es
      | Map.null es = Nothing
      | otherwise =
          let (k0, e0) = Map.findMin es
              (best, _) = Map.foldlWithKey' pick (k0, jceUsedNs e0) es
          in Just best
      where
        pick (_, bt) k e
          | jceUsedNs e < bt = (k, jceUsedNs e)
          | otherwise = (k, bt)

-- ------------------------------------------------------------ worker pool
--
-- A warm pool of persistent @--worker@ subprocesses (external
-- frontend or Stage-2 @SelfHostedCompilerMain --worker@) reused
-- across @ghcd@ requests: one line-framed request in, one response
-- line out, without JVM\/RTS cold-start per module. Workers are
-- checked out under a 'QSem' bound, returned to the idle set while
-- their process is still alive, and dropped (never reused) after
-- any transport or action failure.

-- | A bounded pool of persistent worker processes.
data WorkerPool = WorkerPool
  { wpExe :: !FilePath
  , wpArgs :: ![String]
  , wpSem :: !QSem
  , wpIdle :: !(MVar [(Handle, Handle, Process.ProcessHandle)])
  , wpContentPin :: !(Maybe String)
  }

-- | Full SHA-256 hex pin of a file's current bytes, or 'Nothing'
-- when unreadable or past the SHA-256 length domain. Total (never
-- throws): the pool's spawn recheck compares pins, so two
-- unreadable states compare equal and the existing spawn-failure
-- path reports the real error.
contentPinOfFile :: FilePath -> IO (Maybe String)
contentPinOfFile path = do
  r <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case r of
    Left _ -> return Nothing
    Right bs -> return (sha256HexChecked bs)

-- | Create a pool for @exe args@ with at most @size@ concurrent
-- checkouts. No process starts until the first checkout. The
-- pool retains @exe@'s SHA-256 content pin captured here;
-- 'spawnWorker' rehashes before every spawn and refuses on drift,
-- so a replaced worker binary on disk is never dispatched while
-- resident workers keep running the pinned loaded image.
newWorkerPool :: FilePath -> [String] -> Int -> IO WorkerPool
newWorkerPool exe args size = do
  sem <- newQSem (max 1 size)
  idle <- newMVar []
  pin <- contentPinOfFile exe
  return WorkerPool
    { wpExe = exe
    , wpArgs = args
    , wpSem = sem
    , wpIdle = idle
    , wpContentPin = pin
    }

-- | Idle worker count (for status and tests).
workerPoolIdleCount :: WorkerPool -> IO Int
workerPoolIdleCount pool = length <$> readMVar (wpIdle pool)

-- | Close every idle worker process. Checked-out workers drain on
-- their own 'withPooledWorker' scope.
closeWorkerPool :: WorkerPool -> IO ()
closeWorkerPool pool = do
  workers <- MVar.modifyMVar (wpIdle pool) (\ws -> return ([], ws))
  mapM_ closeWorker workers
  where
    closeWorker (hin, hout, ph) = do
      _ <- try (hClose hin) :: IO (Either IOException ())
      _ <- try (hClose hout) :: IO (Either IOException ())
      _ <- try (Process.terminateProcess ph) :: IO (Either IOException ())
      return ()

-- | Start one worker process with line-buffered pipes, after
-- rechecking the retained content pin: the worker file's live
-- SHA-256 (via 'contentPinOfFile') must still equal the pin
-- captured at pool creation, otherwise the spawn is refused and
-- the replacement binary is never dispatched (callers keep their
-- existing worker-failure fallback). Resident idle workers are
-- the already spawned pinned image and are not respawned here.
spawnWorker :: WorkerPool -> IO (Either String (Handle, Handle, Process.ProcessHandle))
spawnWorker pool = do
  livePin <- contentPinOfFile (wpExe pool)
  if livePin /= wpContentPin pool
    then return (Left "stage2 worker executable drift since pool creation; refusing worker dispatch")
    else spawnWorkerUnchecked pool

spawnWorkerUnchecked :: WorkerPool -> IO (Either String (Handle, Handle, Process.ProcessHandle))
spawnWorkerUnchecked pool = do
  res <- try (Process.createProcess (Process.proc (wpExe pool) (wpArgs pool))
    { Process.std_in = Process.CreatePipe
    , Process.std_out = Process.CreatePipe
    , Process.std_err = Process.Inherit
    , Process.close_fds = True
    }) :: IO (Either IOException (Maybe Handle, Maybe Handle, Maybe Handle, Process.ProcessHandle))
  case res of
    Left ex -> return (Left ("worker spawn failed: " ++ show ex))
    Right (mIn, mOut, _, ph) -> case (mIn, mOut) of
      (Just hin, Just hout) -> do
        bufRes <- try (hSetBuffering hin LineBuffering >> hSetBuffering hout LineBuffering)
          :: IO (Either IOException ())
        case bufRes of
          Left ex -> do
            closeTriple (hin, hout, ph)
            return (Left ("worker buffering failed: " ++ show ex))
          Right () -> return (Right (hin, hout, ph))
      _ -> return (Left "worker pipes unavailable")
  where
    closeTriple (hin, hout, ph) = do
      _ <- try (hClose hin) :: IO (Either IOException ())
      _ <- try (hClose hout) :: IO (Either IOException ())
      _ <- try (Process.terminateProcess ph) :: IO (Either IOException ())
      return ()

-- | Check out one worker, run the action on its @(stdin, stdout)@
-- handles, and return a live worker to the idle set. Transport or
-- action failures drop the worker and report 'Left'.
withPooledWorker :: WorkerPool -> (Handle -> Handle -> IO (Either String a)) -> IO (Either String a)
withPooledWorker pool action =
  bracket_ (waitQSem (wpSem pool)) (signalQSem (wpSem pool)) $ do
    idle <- MVar.modifyMVar (wpIdle pool) $ \ws -> case ws of
      (w : rest) -> return (rest, Just w)
      [] -> return ([], Nothing)
    triple <- case idle of
      Just w -> return (Right w)
      Nothing -> spawnWorker pool
    case triple of
      Left why -> return (Left why)
      Right worker@(hin, hout, ph) -> do
        res <- (action hin hout)
          `catch` (\ex -> return (Left ("worker action failed: " ++ show (ex :: IOException))))
        case res of
          Left why -> do
            dropWorker worker
            return (Left why)
          Right a -> do
            exitState <- Process.getProcessExitCode ph
            case exitState of
              Just _ -> do
                dropWorker worker
                return (Left "worker exited during request")
              Nothing -> do
                modifyMVar_ (wpIdle pool) (return . (worker :))
                return (Right a)
  where
    dropWorker (hin, hout, ph) = do
      _ <- try (hClose hin) :: IO (Either IOException ())
      _ <- try (hClose hout) :: IO (Either IOException ())
      _ <- try (Process.terminateProcess ph) :: IO (Either IOException ())
      return ()

-- | Send one request line and read one response line over a pooled
-- worker: the framing both ends of a @--worker@ loop speak.
requestWorkerLine :: WorkerPool -> String -> IO (Either String String)
requestWorkerLine pool line = withPooledWorker pool $ \hin hout -> do
  res <- try (hPutStrLn hin line >> hFlush hin >> hGetLine hout)
    :: IO (Either IOException String)
  case res of
    Left ex -> return (Left ("worker round-trip failed: " ++ show ex))
    Right resp -> return (Right resp)

-- | Optional Stage-2 worker executable from the environment. 'Nothing'
-- keeps the daemon on the one-shot runner path with zero behavior
-- change.
resolveStage2WorkerExe :: IO (Maybe FilePath)
resolveStage2WorkerExe = do
  raw <- lookupEnv "GHC_JVM_STAGE2_WORKER_EXE"
  case raw of
    Just p | not (null (trim p)) -> return (Just (trim p))
    _ -> return Nothing

-- | Recognize a Stage-2-shaped compile request: no piped stdin, an
-- explicit @--jar@ (or @-o@) output, an optional explicit @-O1@ (the
-- only optimization level the fixed @--worker@ pool serves), every
-- other element a positional @.jstg@ document, and no tabs\/newlines
-- in paths (the tab-framed worker line cannot carry them). Returns
-- @(outJar, jstgInputs)@ with client-absolute paths. ANY other flag
-- (@-O0@, @-O2@, @--prune@, @--repo-root@, @--doc-hash@, @-i...@,
-- unknown @-*@, ...) is 'Nothing' and falls through to the one-shot
-- runner, so a flag-carrying request can never be served (or cached)
-- as fixed @-O1@\/unpruned worker bytes.
stage2WorkerRequest :: FilePath -> [String] -> BS.ByteString -> Maybe (FilePath, [FilePath])
stage2WorkerRequest clientCwd argv stdinBytes
  | not (BS.null stdinBytes) = Nothing
  | otherwise = do
      (outRel, inputsRel) <- splitOut argv
      guardJust (not (null inputsRel))
      guardJust (all isJstgInput inputsRel)
      guardJust (all noBreaks (outRel : inputsRel))
      let out = resolveClientPath clientCwd outRel
          inputs = map (resolveClientPath clientCwd) inputsRel
      guardJust (all noBreaks (out : inputs))
      return (out, inputs)
  where
    guardJust True = Just ()
    guardJust False = Nothing
    noBreaks s = not (null s) && all (\c -> c /= '\t' && c /= '\n' && c /= '\r') s
    -- Strict total parse: exactly one output flag (@--jar@ or @-o@
    -- with a non-empty operand), any number of explicit @-O1@ flags,
    -- and positional inputs. Anything else is 'Nothing'.
    splitOut :: [String] -> Maybe (FilePath, [FilePath])
    splitOut = go Nothing []
      where
        go out acc [] = do
          o <- out
          guardJust (not (null o))
          return (o, reverse acc)
        go _ _ ("-o" : []) = Nothing
        go _ _ ("--jar" : []) = Nothing
        go out acc ("-o" : o : rest) = case out of
          Just _ -> Nothing
          Nothing
            | null o -> Nothing
            | otherwise -> go (Just o) acc rest
        go out acc ("--jar" : o : rest) = case out of
          Just _ -> Nothing
          Nothing
            | null o -> Nothing
            | otherwise -> go (Just o) acc rest
        go out acc ("-O1" : rest) = go out acc rest
        go _ _ (flag : _)
          | "-" `isPrefixOf` flag = Nothing
        go out acc (pos : rest) = go out (pos : acc) rest

writeFrame :: CInt -> Word8 -> BS.ByteString -> IO (Either String ())
writeFrame fd tag payload =
  BS.useAsCStringLen payload $ \(ptr, len) -> do
    let bufPtr = if len == 0 then nullPtr else castPtr ptr
    rc <- c_ghcd_write_frame fd tag bufPtr (fromIntegral len)
    if rc == 0
      then return (Right ())
      else return (Left "failed to write frame to daemon socket")

readFrame :: CInt -> IO (Either String (Word8, BS.ByteString))
readFrame fd =
  alloca $ \tagPtr ->
    alloca $ \lenPtr -> do
      hdrRc <- c_ghcd_read_frame_header fd tagPtr lenPtr
      if hdrRc /= 0
        then return (Left "failed to read frame header from daemon socket")
        else do
          tag <- peek tagPtr
          len <- peek lenPtr
          if len == 0
            then return (Right (tag, BS.empty))
            else if len > maxFramePayloadBytes
              then return (Left "daemon frame exceeds maximum payload size")
              else allocaBytes (fromIntegral len) $ \bufPtr -> do
                bodyRc <- c_ghcd_read_exact fd (castPtr bufPtr) len
                if bodyRc /= 0
                  then return (Left "failed to read frame payload from daemon socket")
                  else do
                    bs <- BS.packCStringLen (bufPtr, fromIntegral len)
                    return (Right (tag, bs))

-- ------------------------------------------------------------ daemon server

-- | Status JSON carrying the startup-retained content identity
-- (daemon245): @compiler_id@ is the server's full 64-char SHA-256
-- loaded-artifact identity captured at startup (or the literal
-- @unavailable@ when that capture refused) and @link_schema@ names
-- the format epoch, so a client can refuse a stale or
-- replaced-pathname daemon before sending any compile. Both fields
-- are plain JSON scalars here because the id is lowercase hex (or
-- the fixed @unavailable@ literal).
formatStatusJson :: String -> Int -> Int -> Int -> Int -> Int -> DaemonState -> BS.ByteString
formatStatusJson compilerId pid maxJobs warmEntries cacheEntries cacheBytes st =
  let json =
        "{\"active_jobs\":" ++ show (dsActiveJobs st)
          ++ ",\"cache_hits\":" ++ show (dsCacheHits st)
          ++ ",\"completed_jobs\":" ++ show (dsCompletedJobs st)
          ++ ",\"compiler_id\":\"" ++ compilerId ++ "\""
          ++ ",\"jar_cache_bytes\":" ++ show cacheBytes
          ++ ",\"jar_cache_entries\":" ++ show cacheEntries
          ++ ",\"link_schema\":3"
          ++ ",\"max_jobs\":" ++ show maxJobs
          ++ ",\"peak_active_jobs\":" ++ show (dsPeakActiveJobs st)
          ++ ",\"pid\":" ++ show pid
          ++ ",\"status\":\"ok\""
          ++ ",\"warm_boot_entries\":" ++ show warmEntries
          ++ "}\n"
  in case encodeUtf8 json of
    Right bs -> bs
    Left _ -> BS.empty

formatStopJson :: Int -> BS.ByteString
formatStopJson pid =
  case encodeUtf8 ("{\"status\":\"stopping\",\"pid\":" ++ show pid ++ "}\n") of
    Right bs -> bs
    Left _ -> BS.empty

-- | Run the persistent compiler daemon server loop (@--daemon-serve@).
runDaemonServe
  :: (Maybe FilePath -> IO (Either String FilePath))
  -> CompilerJobRunner
  -> DaemonConfig
  -> IO ()
runDaemonServe locateRepo runner cfg = do
  sockPath <- resolveSocketPath (dcSocketPath cfg)
  dirsOk <- ensureSecureDir (takeDirectory sockPath)
  when (not dirsOk) $ do
    hPutStrLn stderr ("jvm-unknown-java25-ghc: daemon cannot create socket directory: " ++ takeDirectory sockPath)
    exitWith (ExitFailure 1)
  maxJobs <- resolveCores (dcCores cfg)
  idleMs <- resolveIdleTimeoutMs (dcIdleTimeoutMs cfg)
  repoResult <- locateRepo (dcRepoRoot cfg)
  repo <- case repoResult of
    Left why -> do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: daemon cannot locate repo root: " ++ why)
      exitWith (ExitFailure 1)
    Right r -> return r
  let lockPath = sockPath ++ ".daemon.lock"
  lockFd <- withCString lockPath c_ghcd_flock_try_acquire
  when (lockFd < 0) $ do
    -- Another daemon instance already holds the lifetime lock for this
    -- socket: this process is NOT the daemon for it, so exiting
    -- success would silently leave the incumbent (possibly stale)
    -- daemon serving. Fail loudly instead (daemon239).
    hPutStrLn stderr ("jvm-unknown-java25-ghc: daemon socket already served by another process: " ++ sockPath)
    exitWith (ExitFailure 1)
  (`finally` c_ghcd_flock_release lockFd) $ do
    sem <- newQSem maxJobs
    -- Wave 18 warm layers: the content-addressed artifact cache plus
    -- an optional persistent Stage-2 worker pool (only when
    -- @GHC_JVM_STAGE2_WORKER_EXE@ names a @--worker@ binary; unset
    -- keeps the one-shot runner path with zero behavior change).
    -- Daemon245: capture the ONE SHA-256 loaded-artifact identity
    -- once, synchronously before listen (status must answer with
    -- the retained value while the forked preload below is still
    -- running), and retain it for the process life. It is never
    -- rewritten: compile handlers recompute and refuse on drift
    -- instead of resealing. See Note [Daemon245 SHA-256
    -- loaded-artifact identity].
    startupIdentity <- daemonArtifactIdentity repo
    identityRef <- newIORef startupIdentity
    jarCache <- newJarCache (Just (takeDirectory sockPath </> "jar-cache"))
    mWorkerExe <- resolveStage2WorkerExe
    stage2Pool <- case mWorkerExe of
      Just exe -> fmap Just (newWorkerPool exe ["--worker"] maxJobs)
      Nothing -> return Nothing
    now0 <- getMonotonicTimeNSec
    stateVar <- newMVar DaemonState
      { dsActiveJobs = 0
      , dsPeakActiveJobs = 0
      , dsCompletedJobs = 0
      , dsCacheHits = 0
      , dsStopping = False
      , dsLastActivityNs = now0
      }
    pidC <- c_ghcd_getpid
    let pid = fromIntegral pidC :: Int
    -- Note [Early listen before boot preload]
    -- Bind+listen BEFORE preloading the boot cache. Preload time is
    -- load-sensitive and was observed beyond the Python lifecycle's
    -- 120 s readiness bound under Pixel load (job-1706/job-1707:
    -- "daemon did not answer within 120s on ghcd.sock; continuing
    -- with cold compile"), turning sweeps into cold unsharded runs.
    -- Status/stop are answered immediately (warm_boot_entries reads
    -- 0 from 'warmRef' while warming); compile handlers block on
    -- 'bootCacheVar' until the forked preload fills it and fail
    -- closed (rc 1 frame) when preload fails. 'bootDoneRef' keeps
    -- the idle/stop exit from firing mid-preload.
    listenFd <- withCString sockPath (\cs -> c_ghcd_unix_listen cs 128)
    when (listenFd < 0) $ do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: daemon failed to listen on socket: " ++ sockPath)
      exitWith (ExitFailure 1)
    bootCacheVar <- MVar.newEmptyMVar
    warmRef <- newIORef 0
    bootDoneRef <- newIORef False
    _ <- forkIO $ do
      -- 'try' so a throwing preload still fills 'bootCacheVar'
      -- (compile handlers fail closed rc 1 instead of blocking).
      preloadResult <- try (preloadBootCache
        (repo </> ".build/boot-archive/boot-archive.jar")
        (Just (repo </> ".build/boot-archive/boot-links-stored.jar"))
        (repo </> ".build/deps/bcprov-jdk18on-1.83.jar")
        (repo </> ".build/jvm/rts")
        (Just (repo </> ".build/boot-archive/native"))
        (Just (repo </> ".build/boot-archive/licenses")))
        :: IO (Either IOException (Either String PreloadedBootCache))
      let cacheResult = case preloadResult of
            Left ex -> Left (show ex)
            Right r -> r
      case cacheResult of
        Left why -> do
          hPutStrLn stderr ("jvm-unknown-java25-ghc: daemon boot cache preload failed: " ++ why)
          MVar.putMVar bootCacheVar (Left why)
          writeIORef bootDoneRef True
          modifyMVar_ stateVar (\st -> return st { dsStopping = True })
        Right c -> do
          writeIORef warmRef
            (length (pbcBootEntries c)
              + length (pbcStoredLinks c)
              + length (pbcDepEntries c)
              + length (pbcRtsEntries c))
          MVar.putMVar bootCacheVar (Right c)
          writeIORef bootDoneRef True
          now <- getMonotonicTimeNSec
          modifyMVar_ stateVar (\st -> return st { dsLastActivityNs = now })
    let cleanupSocket = do
          c_ghcd_close_fd listenFd
          _ <- withCString sockPath c_ghcd_unlink_socket
          maybe (return ()) closeWorkerPool stage2Pool
          return ()
    (`finally` cleanupSocket) $ do
      acceptLoop runner listenFd pid maxJobs idleMs warmRef bootDoneRef repo bootCacheVar sem stateVar jarCache identityRef stage2Pool
      waitForActiveJobs stateVar

waitForActiveJobs :: MVar DaemonState -> IO ()
waitForActiveJobs stateVar = do
  st <- readMVar stateVar
  when (dsActiveJobs st > 0) $ do
    threadDelay 10000
    waitForActiveJobs stateVar

acceptLoop
  :: CompilerJobRunner
  -> CInt
  -> Int
  -> Int
  -> Int
  -> IORef Int
  -> IORef Bool
  -> FilePath
  -> MVar (Either String PreloadedBootCache)
  -> QSem
  -> MVar DaemonState
  -> MVar JarCache
  -> IORef (Either String String)
  -> Maybe WorkerPool
  -> IO ()
acceptLoop runner listenFd pid maxJobs idleMs warmRef bootDoneRef repo bootCacheVar sem stateVar jarCache identityRef stage2Pool = do
  st0 <- readMVar stateVar
  bootDone <- readIORef bootDoneRef
  -- Explicit stop (or preload-failure stop) exits promptly even
  -- mid-preload; only the idle exit below waits for 'bootDone'.
  if dsStopping st0 && dsActiveJobs st0 == 0
    then return ()
    else do
      let pollSliceMs = min 25 (max 10 idleMs)
      clientFd <- c_ghcd_unix_accept listenFd (fromIntegral pollSliceMs)
      if clientFd == -2
        then do
          st <- readMVar stateVar
          now <- getMonotonicTimeNSec
          let idleElapsedMs = fromIntegral ((now - dsLastActivityNs st) `div` 1000000) :: Int
              shouldExit =
                (dsStopping st && dsActiveJobs st == 0)
                  || (bootDone && dsActiveJobs st == 0 && idleElapsedMs >= idleMs)
          if shouldExit
            then return ()
            else acceptLoop runner listenFd pid maxJobs idleMs warmRef bootDoneRef repo bootCacheVar sem stateVar jarCache identityRef stage2Pool
        else if clientFd < 0
          then return ()
          else do
            now <- getMonotonicTimeNSec
            modifyMVar_ stateVar (\st -> return (if dsStopping st then st else st { dsLastActivityNs = now }))
            _ <- forkIO $
              handleClient runner clientFd pid maxJobs warmRef repo bootCacheVar sem stateVar jarCache identityRef stage2Pool
                `finally` c_ghcd_close_fd clientFd
            acceptLoop runner listenFd pid maxJobs idleMs warmRef bootDoneRef repo bootCacheVar sem stateVar jarCache identityRef stage2Pool

-- | Serve one Stage-2-shaped request through the warm worker pool.
-- 'Nothing' means the pool is absent, the request is not
-- Stage-2-shaped, or the worker failed: the caller falls through to
-- the one-shot runner, so unconfigured requests never change
-- behavior.
tryStage2Worker :: Maybe WorkerPool -> FilePath -> [String] -> BS.ByteString -> IO (Maybe (Int, BS.ByteString, BS.ByteString))
tryStage2Worker Nothing _ _ _ = return Nothing
tryStage2Worker (Just pool) clientCwd normArgv stdinBytes =
  case stage2WorkerRequest clientCwd normArgv stdinBytes of
    Nothing -> return Nothing
    Just (outJar, inputs) -> do
      let line = outJar ++ "\t" ++ intercalate "\t" inputs
      resp <- requestWorkerLine pool line
      case resp of
        Left _ -> return Nothing
        Right out -> case parseWorkerOk out of
          Nothing -> return Nothing
          Just size -> do
            content <- try (BS.readFile outJar) :: IO (Either IOException BS.ByteString)
            case content of
              Left _ -> return Nothing
              Right bs
                | BS.length bs == size -> return (Just (0, bs, BS.empty))
                | otherwise -> return Nothing
  where
    parseWorkerOk :: String -> Maybe Int
    parseWorkerOk out = case Prelude.words out of
      ["OK", sizeText] -> readMaybe sizeText
      _ -> Nothing

handleClient
  :: CompilerJobRunner
  -> CInt
  -> Int
  -> Int
  -> IORef Int
  -> FilePath
  -> MVar (Either String PreloadedBootCache)
  -> QSem
  -> MVar DaemonState
  -> MVar JarCache
  -> IORef (Either String String)
  -> Maybe WorkerPool
  -> IO ()
handleClient runner clientFd pid maxJobs warmRef repo bootCacheVar sem stateVar jarCache identityRef stage2Pool = do
  frameResult <- readFrame clientFd
  case frameResult of
    Left _ -> return ()
    Right (tag, payload)
      | tag == tagStatusReq -> do
          st <- readMVar stateVar
          (entries, bytes, _) <- jarCacheStats jarCache
          warmEntries <- readIORef warmRef
          retained <- readIORef identityRef
          let statusCompilerId = either (const "unavailable") id retained
          _ <- writeFrame clientFd tagStatusResp (formatStatusJson statusCompilerId pid maxJobs warmEntries entries bytes st)
          return ()
      | tag == tagStopReq -> do
          now <- getMonotonicTimeNSec
          modifyMVar_ stateVar (\st -> return (st { dsStopping = True, dsLastActivityNs = now }))
          _ <- writeFrame clientFd tagStopResp (formatStopJson pid)
          return ()
      | tag == tagCompileReq -> do
          bootResult <- readMVar bootCacheVar
          case bootResult of
            Left why -> do
              let errBs = case encodeUtf8 ("jvm-unknown-java25-ghc: daemon boot cache preload failed: " ++ why ++ "\n") of
                    Right bs -> bs
                    Left _ -> BS.empty
              _ <- writeFrame clientFd tagCompileResp (encodeCompileResp 1 BS.empty errBs)
              return ()
            Right bootCache -> do
              -- Daemon245 compile boundary: recheck the full SHA-256
              -- loaded-artifact identity against the startup-retained
              -- value BEFORE any cache lookup or runner call. Drift
              -- or an unreadable artifact refuses rc 1 and never
              -- reseals: the retained identity is not rewritten, so
              -- this old process cannot serve new on-disk code or
              -- stale cache entries under a replaced toolchain.
              retained <- readIORef identityRef
              live <- daemonArtifactIdentity repo
              case (retained, live) of
                (Right retainedHex, Right liveHex)
                  | retainedHex == liveHex && length retainedHex == 64 ->
                      serveCompile payload retainedHex bootCache
                _ -> do
                  let errBs = case encodeUtf8 "jvm-unknown-java25-ghc: daemon toolchain identity drift since startup or unreadable toolchain artifact; refusing compile (restart the daemon)\n" of
                        Right bs -> bs
                        Left _ -> BS.empty
                  _ <- writeFrame clientFd tagCompileResp (encodeCompileResp 1 BS.empty errBs)
                  return ()
      | otherwise -> return ()
  where
    -- | Serve one compile payload whose loaded-artifact identity
    -- the compile boundary just rechecked. The jar-cache key leg
    -- is that retained full identity, so entries minted under a
    -- previous toolchain can never be served here.
    serveCompile :: BS.ByteString -> String -> PreloadedBootCache -> IO ()
    serveCompile payload compilerId bootCache =
      case decodeCompileReq payload of
        Left why -> do
          let errBs = case encodeUtf8 ("jvm-unknown-java25-ghc: daemon protocol error: " ++ why ++ "\n") of
                Right bs -> bs
                Left _ -> BS.empty
          _ <- writeFrame clientFd tagCompileResp (encodeCompileResp 1 BS.empty errBs)
          return ()
        Right (clientCwd, rawArgv, stdinBytes) -> do
          let normArgv = normalizeDaemonArgv rawArgv
          key <- jarCacheKey compilerId clientCwd normArgv stdinBytes
          cached <- lookupJarCache jarCache key
          case cached of
            Just triple -> completeRequest triple True
            Nothing -> do
              staged <- withActiveJob
                (tryStage2Worker stage2Pool clientCwd normArgv stdinBytes)
              case staged of
                Just triple@(c, o, e) -> do
                  when (c == 0) (insertJarCache jarCache key c o e)
                  completeRequest triple False
                Nothing -> do
                  (code, outBs, errBs) <- runOneShot bootCache clientCwd normArgv stdinBytes
                  when (code == 0) (insertJarCache jarCache key code outBs errBs)
                  _ <- writeFrame clientFd tagCompileResp (encodeCompileResp code outBs errBs)
                  return ()
    -- | Record a finished request (cache hit or warm-worker
    -- result) that never became an active runner job.
    completeRequest (c, o, e) hitCache = do
      modifyMVar_ stateVar $ \st -> do
        now <- getMonotonicTimeNSec
        return st
          { dsCompletedJobs = dsCompletedJobs st + 1
          , dsCacheHits = dsCacheHits st + (if hitCache then 1 else 0)
          , dsLastActivityNs = now
          }
      _ <- writeFrame clientFd tagCompileResp (encodeCompileResp c o e)
      return ()
    -- | Run an action as a bounded active job with
    -- peak\/idle accounting, even when it fails.
    withActiveJob action = bracket_ (waitQSem sem) (signalQSem sem) $ do
      modifyMVar_ stateVar $ \st -> do
        now <- getMonotonicTimeNSec
        let active' = dsActiveJobs st + 1
            peak' = max (dsPeakActiveJobs st) active'
        return st
          { dsActiveJobs = active'
          , dsPeakActiveJobs = peak'
          , dsLastActivityNs = now
          }
      res <- action `finally` modifyMVar_ stateVar (\st -> do
        now <- getMonotonicTimeNSec
        return st
          { dsActiveJobs = max 0 (dsActiveJobs st - 1)
          , dsLastActivityNs = now
          })
      return res
    -- | The historical one-shot runner path, unchanged.
    runOneShot bootCache clientCwd0 normArgv0 stdinBytes0 =
      bracket_ (waitQSem sem) (signalQSem sem) $ do
      modifyMVar_ stateVar $ \st -> do
        now <- getMonotonicTimeNSec
        let active' = dsActiveJobs st + 1
            peak' = max (dsPeakActiveJobs st) active'
        return st
          { dsActiveJobs = active'
          , dsPeakActiveJobs = peak'
          , dsLastActivityNs = now
          }
      jobResult <- try (runner repo (Just bootCache) clientCwd0 normArgv0 stdinBytes0)
        :: IO (Either IOException (Int, BS.ByteString, BS.ByteString, Bool))
      case jobResult of
        Left ex -> do
          modifyMVar_ stateVar $ \st -> do
            now <- getMonotonicTimeNSec
            return st
              { dsActiveJobs = max 0 (dsActiveJobs st - 1)
              , dsCompletedJobs = dsCompletedJobs st + 1
              , dsLastActivityNs = now
              }
          let msg = "jvm-unknown-java25-ghc: internal daemon error: " ++ show ex ++ "\n"
              errBytes = case encodeUtf8 msg of
                Right b -> b
                Left _ -> BS.empty
          return (1, BS.empty, errBytes)
        Right (c, o, e, hitCache) -> do
          modifyMVar_ stateVar $ \st -> do
            now <- getMonotonicTimeNSec
            return st
              { dsActiveJobs = max 0 (dsActiveJobs st - 1)
              , dsCompletedJobs = dsCompletedJobs st + 1
              , dsCacheHits = dsCacheHits st + (if hitCache then 1 else 0)
              , dsLastActivityNs = now
              }
          return (c, o, e)

-- ------------------------------------------------------------ thin client

connectOrSpawnDaemon
  :: (Maybe FilePath -> IO (Either String FilePath))
  -> DaemonConfig
  -> FilePath
  -> IO (Either String CInt)
connectOrSpawnDaemon locateRepo cfg sockPath = do
  fd0 <- withCString sockPath c_ghcd_unix_connect
  if fd0 >= 0
    then return (Right fd0)
    else do
      -- Make sure the nested socket/lock parent hierarchy exists before
      -- acquiring the spawn lock (the C lock/listen helpers re-check).
      _ <- ensureSecureDir (takeDirectory sockPath)
      let spawnLockPath = sockPath ++ ".spawn.lock"
      lockFd <- withCString spawnLockPath c_ghcd_flock_acquire
      if lockFd < 0
        then return (Left ("cannot acquire daemon spawn lock: " ++ spawnLockPath))
        else (`finally` c_ghcd_flock_release lockFd) $ do
          fd1 <- withCString sockPath c_ghcd_unix_connect
          if fd1 >= 0
            then return (Right fd1)
            else do
              exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
              case exeResult of
                Left err -> return (Left ("cannot resolve executable path for daemon spawn: " ++ show err))
                Right exePath -> do
                  repoResult <- locateRepo (dcRepoRoot cfg)
                  let repoRoot = case repoResult of
                        Right r -> r
                        Left _ -> ""
                  cores <- resolveCores (dcCores cfg)
                  idleMs <- resolveIdleTimeoutMs (dcIdleTimeoutMs cfg)
                  spawnRc <- withCString exePath $ \exeCs ->
                    withCString sockPath $ \sockCs ->
                      withCString repoRoot $ \repoCs ->
                        c_ghcd_spawn_daemon_detached
                          exeCs
                          sockCs
                          repoCs
                          (fromIntegral cores)
                          (fromIntegral idleMs)
                  if spawnRc /= 0
                    then return (Left "failed to spawn background compiler daemon")
                    else waitForDaemonSocket sockPath daemonSocketWaitAttempts

-- | Maximum 25 ms polling attempts waiting for a freshly spawned daemon
-- socket (7200 * 25 ms = 180 s).
--
-- See Note [Cold-start boot preload socket wait].
daemonSocketWaitAttempts :: Int
daemonSocketWaitAttempts = 7200

{- Note [Cold-start boot preload socket wait]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Before calling 'c_ghcd_unix_listen', 'runDaemonServe' preloads
@boot-archive.jar@ and @boot-links-stored.jar@ (approx. 51 MB) into memory.
Under heavy concurrent host load (multiple parallel workers/compiles), cold
preload was observed to take ~50s before binding @ghcd.sock@, causing the
prior 1200 * 25ms (30s) polling budget to time out in client compiles and
@ClassFileWriterCheck.testZeroPythonNativeGhcdDaemon@. Raising the budget to
7200 attempts (180s) preserves instant return when the socket binds early
while tolerating loaded cold starts. Negative attempt counts also guard
with @<= 0@ so invalid retry budgets fail closed instead of recursing.
The socket now binds before preload (see Note [Early listen before boot
preload]), so this budget only bounds the connect race, not preload.
-}

waitForDaemonSocket :: FilePath -> Int -> IO (Either String CInt)
waitForDaemonSocket sockPath attemptsLeft
  | attemptsLeft <= 0 =
      return (Left ("timed out waiting for compiler daemon socket: " ++ sockPath))
  | otherwise = do
      fd <- withCString sockPath c_ghcd_unix_connect
      if fd >= 0
        then return (Right fd)
        else do
          threadDelay 25000
          waitForDaemonSocket sockPath (attemptsLeft - 1)

-- | Query a running daemon (@--daemon-status@) and print its canonical
-- JSON status to @stdout@.
runDaemonStatus :: DaemonConfig -> IO ()
runDaemonStatus cfg = do
  sockPath <- resolveSocketPath (dcSocketPath cfg)
  fd <- withCString sockPath c_ghcd_unix_connect
  if fd < 0
    then do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: daemon is not running on socket: " ++ sockPath)
      exitWith (ExitFailure 1)
    else (`finally` c_ghcd_close_fd fd) $ do
      wResult <- writeFrame fd tagStatusReq BS.empty
      case wResult of
        Left why -> do
          hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
          exitWith (ExitFailure 1)
        Right () -> do
          rResult <- readFrame fd
          case rResult of
            Right (tag, payload) | tag == tagStatusResp -> do
              BS.putStr payload
              hFlush stdout
              exitWith ExitSuccess
            Left why -> do
              hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
              exitWith (ExitFailure 1)
            Right (tag, _) -> do
              hPutStrLn stderr ("jvm-unknown-java25-ghc: unexpected daemon status tag: " ++ show tag)
              exitWith (ExitFailure 1)

-- | Stop a running daemon (@--daemon-stop@) and wait for its socket to
-- close cleanly.
runDaemonStop :: DaemonConfig -> IO ()
runDaemonStop cfg = do
  sockPath <- resolveSocketPath (dcSocketPath cfg)
  fd <- withCString sockPath c_ghcd_unix_connect
  if fd < 0
    then exitWith ExitSuccess
    else do
      _ <- (`finally` c_ghcd_close_fd fd) $ do
        _ <- writeFrame fd tagStopReq BS.empty
        _ <- readFrame fd
        return ()
      waitForSocketGone sockPath 200
      exitWith ExitSuccess
  where
    waitForSocketGone :: FilePath -> Int -> IO ()
    waitForSocketGone _ 0 = return ()
    waitForSocketGone sockPath k = do
      threadDelay 35000
      fdCheck <- withCString sockPath c_ghcd_unix_connect
      if fdCheck < 0
        then return ()
        else do
          c_ghcd_close_fd fdCheck
          waitForSocketGone sockPath (k - 1)

-- | True only when positional @-@ (stdin input source) is present in
-- normalized arguments, skipping option arguments such as
-- @--jstg-out -@, @-o <file>@, @-i <dir>@, and @--repo-root <dir>@.
hasStdinSource :: [String] -> Bool
hasStdinSource [] = False
hasStdinSource ("--jstg-out" : _ : rest) = hasStdinSource rest
hasStdinSource ("-o" : _ : rest) = hasStdinSource rest
hasStdinSource ("-i" : _ : rest) = hasStdinSource rest
hasStdinSource ("--repo-root" : _ : rest) = hasStdinSource rest
hasStdinSource ("-" : _) = True
hasStdinSource (_ : rest) = hasStdinSource rest

-- | Verify the serving daemon's startup-retained identity
-- (daemon245) over a dedicated status connection (the server
-- answers one frame per connection): its status must carry this
-- client's full SHA-256 loaded-artifact identity, recomputed here
-- from the located repo root over the same artifact set the server
-- preloads, plus link schema 3. Any mismatch, unreadable status,
-- unlocatable repo, or absent identity refuses BEFORE a compile is
-- sent, so a stale daemon left behind by a replaced executable --
-- or by edited boot, RTS, native, license or bcprov artifacts --
-- never compiles under the new toolchain's name.
verifyDaemonToolchain
  :: (Maybe FilePath -> IO (Either String FilePath))
  -> DaemonConfig
  -> FilePath
  -> IO (Either String ())
verifyDaemonToolchain locateRepo cfg sockPath = do
  repoResult <- locateRepo (dcRepoRoot cfg)
  case repoResult of
    Left why -> return (Left ("daemon toolchain identity unavailable: cannot locate repo root: " ++ why))
    Right repo -> do
      expectedResult <- daemonArtifactIdentity repo
      case expectedResult of
        Left why -> return (Left why)
        Right expected -> verifyAgainst expected
  where
    verifyAgainst expected = do
      fd <- withCString sockPath c_ghcd_unix_connect
      if fd < 0
        then return (Left ("daemon is not running on socket: " ++ sockPath))
        else (`finally` c_ghcd_close_fd fd) $ do
          wResult <- writeFrame fd tagStatusReq BS.empty
          case wResult of
            Left why -> return (Left why)
            Right () -> do
              rResult <- readFrame fd
              case rResult of
                Right (tag, payload) | tag == tagStatusResp ->
                  case decodeNameBytes payload of
                    Left _ -> return (Left "daemon status is not valid UTF-8; refusing to compile")
                    Right txt
                      | ("\"compiler_id\":\"" ++ expected ++ "\"") `isInfixOf` txt
                          && "\"link_schema\":3" `isInfixOf` txt -> return (Right ())
                      | otherwise -> return (Left "daemon toolchain identity mismatch (stale daemon or replaced toolchain); restart the daemon")
                Right (tag, _) -> return (Left ("unexpected daemon status tag: " ++ show tag))
                Left why -> return (Left why)
    isInfixOf :: String -> String -> Bool
    isInfixOf needle haystack = any (needle `isPrefixOf`) (tails haystack)
    tails :: [a] -> [[a]]
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

-- | Execute a compilation via the persistent @ghcd@ daemon (thin
-- client mode, @--daemon@ or @GHC_JVM_USE_DAEMON=1@), auto-spawning
-- the daemon under an exclusive @flock@ lock when the socket is cold.
runDaemonClientCompile
  :: (Maybe FilePath -> IO (Either String FilePath))
  -> DaemonConfig
  -> IO ()
runDaemonClientCompile locateRepo cfg = do
  sockPath <- resolveSocketPath (dcSocketPath cfg)
  cwd <- getCurrentDirectory
  -- Forward the client program identity so a daemon spawned from a
  -- @jvm-unknown-java25-graal-ghc@ symlink inherits the graal
  -- bindist via @GHC_JVM_ARGV0@ (the spawned server's own
  -- @getProgName@ would otherwise report the canonical binary).
  progForward <- try getProgName :: IO (Either IOException String)
  case progForward of
    Right prog | not (null prog) -> do
      _ <- try (setEnv "GHC_JVM_ARGV0" prog) :: IO (Either IOException ())
      return ()
    _ -> return ()
  let normArgs = normalizeDaemonArgv (dcRemainingArgs cfg)
  stdinResult <- if hasStdinSource normArgs
    then do
      res <- try BS.getContents :: IO (Either IOException BS.ByteString)
      case res of
        Left err -> return (Left ("cannot read stdin: " ++ show err))
        Right bs -> return (Right bs)
    else return (Right BS.empty)
  stdinBytes <- case stdinResult of
    Left why -> do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
      exitWith (ExitFailure 1)
    Right bs -> return bs
  reqPayload <- case encodeCompileReq cwd normArgs stdinBytes of
    Left why -> do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
      exitWith (ExitFailure 1)
    Right p -> return p
  connResult <- connectOrSpawnDaemon locateRepo cfg sockPath
  -- daemon245: refuse a stale-identity daemon before compiling.
  verified <- case connResult of
    Left why -> do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
      exitWith (ExitFailure 1)
    Right fd0 -> do
      v <- verifyDaemonToolchain locateRepo cfg sockPath
      case v of
        Left why -> do
          _ <- try (c_ghcd_close_fd fd0) :: IO (Either IOException ())
          hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
          exitWith (ExitFailure 1)
        Right () -> return fd0
  case verified of
    fd -> (`finally` c_ghcd_close_fd fd) $ do
      wResult <- writeFrame fd tagCompileReq reqPayload
      case wResult of
        Left why -> do
          hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
          exitWith (ExitFailure 1)
        Right () -> do
          rResult <- readFrame fd
          case rResult of
            Left why -> do
              hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
              exitWith (ExitFailure 1)
            Right (tag, respPayload)
              | tag == tagCompileResp ->
                  case decodeCompileResp respPayload of
                    Left why -> do
                      hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
                      exitWith (ExitFailure 1)
                    Right (exitCode, outBytes, errBytes) -> do
                      when (not (BS.null outBytes)) $ do
                        BS.putStr outBytes
                        hFlush stdout
                      when (not (BS.null errBytes)) $ do
                        case decodeNameBytes errBytes of
                          Right txt -> hPutStr stderr txt
                          Left _ -> BS.hPut stderr errBytes
                        hFlush stderr
                      if exitCode == 0
                        then exitWith ExitSuccess
                        else exitWith (ExitFailure exitCode)
              | otherwise -> do
                  hPutStrLn stderr ("jvm-unknown-java25-ghc: unexpected daemon response tag: " ++ show tag)
                  exitWith (ExitFailure 1)
