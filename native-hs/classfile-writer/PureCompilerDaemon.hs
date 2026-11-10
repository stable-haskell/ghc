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
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar_
  , newMVar
  , readMVar
  )
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, SomeException, bracket_, finally, try)
import Control.Monad (when)
import Data.Bits (shiftL, shiftR, xor, (.&.))
import qualified Data.ByteString as BS
import Data.Char (isDigit, isSpace, toLower)
import Data.List (isPrefixOf)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (getCurrentDirectory)
import System.Environment (getExecutablePath, getProgName, lookupEnv, setEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), isRelative, takeDirectory)
import System.IO (hFlush, hPutStr, hPutStrLn, stderr, stdout)
import Text.Read (readMaybe)

import ExecutableJarAssembler
  ( PreloadedBootCache (..)
  , preloadBootCache
  )
import JarWriter (decodeNameBytes, encodeUtf8)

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
parseDaemonFlags :: [String] -> Either String DaemonConfig
parseDaemonFlags = go initCfg
  where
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
            , dcRemainingArgs = dcRemainingArgs cfg ++ ["--repo-root", dir]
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
      | otherwise = go (cfg { dcRemainingArgs = dcRemainingArgs cfg ++ [arg] }) rest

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

-- | Maximum sanitized @\<compiler-id\>@ length (the default hash is 12
-- chars, leaving headroom for explicit ids).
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

-- | 64-bit FNV-1a over the UTF-8 bytes, rendered as 12 lowercase hex
-- digits (the low 48 bits): deterministic, path-safe and bounded.
fnv1aHex12 :: BS.ByteString -> String
fnv1aHex12 bs =
  let h = BS.foldl' step 14695981039346656037 bs
      step :: Word64 -> Word8 -> Word64
      step acc b = (acc `xor` fromIntegral b) * 1099511628211
      masked :: Word64
      masked = h .&. 0xffffffffffff
  in [hexDigit ((masked `shiftR` s) .&. 0xf) | s <- [44,40 .. 0]]
  where
    hexDigit :: Word64 -> Char
    hexDigit n = "0123456789abcdef" !! fromIntegral n

-- | Default compiler id for an executable path: the 12-char FNV-1a
-- hash of its UTF-8 bytes, or 'defaultDaemonCompilerId' when the path
-- is empty or unencodable.
defaultCompilerIdForExe :: FilePath -> String
defaultCompilerIdForExe exePath =
  case encodeUtf8 exePath of
    Right bs | not (BS.null bs) -> fnv1aHex12 bs
    _ -> defaultDaemonCompilerId

-- | Resolve the default compiler id: @GHC_DAEMON_COMPILER_ID@ is
-- handled by the caller; here hash the resolved executable path.
resolveDefaultCompilerId :: IO String
resolveDefaultCompilerId = do
  exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
  case exeResult of
    Left _ -> return defaultDaemonCompilerId
    Right exePath ->
      let cid = defaultCompilerIdForExe exePath
      in return (if null cid then defaultDaemonCompilerId else cid)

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
-- @GHC_DAEMON_COMPILER_ID@ (default: 12-char FNV-1a hash of the
-- resolved executable path). Both components are sanitized and bounded
-- so @\<socket\>.daemon.lock@ is always at most 96 bytes long.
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

formatStatusJson :: Int -> Int -> Int -> DaemonState -> BS.ByteString
formatStatusJson pid maxJobs warmEntries st =
  let json =
        "{\"active_jobs\":" ++ show (dsActiveJobs st)
          ++ ",\"cache_hits\":" ++ show (dsCacheHits st)
          ++ ",\"completed_jobs\":" ++ show (dsCompletedJobs st)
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
  when (lockFd < 0) $
    -- Another daemon instance already holds the lifetime lock for this socket.
    exitWith ExitSuccess
  (`finally` c_ghcd_flock_release lockFd) $ do
    cacheResult <- preloadBootCache
      (repo </> ".build/boot-archive/boot-archive.jar")
      (Just (repo </> ".build/boot-archive/boot-links-stored.jar"))
      (repo </> ".build/deps/bcprov-jdk18on-1.83.jar")
      (repo </> ".build/jvm/rts")
      (Just (repo </> ".build/boot-archive/native"))
      (Just (repo </> ".build/boot-archive/licenses"))
    bootCache <- case cacheResult of
      Left why -> do
        hPutStrLn stderr ("jvm-unknown-java25-ghc: daemon boot cache preload failed: " ++ why)
        exitWith (ExitFailure 1)
      Right c -> return c
    let warmEntries =
          length (pbcBootEntries bootCache)
            + length (pbcStoredLinks bootCache)
            + length (pbcDepEntries bootCache)
            + length (pbcRtsEntries bootCache)
    sem <- newQSem maxJobs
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
    listenFd <- withCString sockPath (\cs -> c_ghcd_unix_listen cs 128)
    when (listenFd < 0) $ do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: daemon failed to listen on socket: " ++ sockPath)
      exitWith (ExitFailure 1)
    let cleanupSocket = do
          c_ghcd_close_fd listenFd
          _ <- withCString sockPath c_ghcd_unlink_socket
          return ()
    (`finally` cleanupSocket) $ do
      acceptLoop runner listenFd pid maxJobs idleMs warmEntries repo bootCache sem stateVar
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
  -> Int
  -> FilePath
  -> PreloadedBootCache
  -> QSem
  -> MVar DaemonState
  -> IO ()
acceptLoop runner listenFd pid maxJobs idleMs warmEntries repo bootCache sem stateVar = do
  st0 <- readMVar stateVar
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
                  || (dsActiveJobs st == 0 && idleElapsedMs >= idleMs)
          if shouldExit
            then return ()
            else acceptLoop runner listenFd pid maxJobs idleMs warmEntries repo bootCache sem stateVar
        else if clientFd < 0
          then return ()
          else do
            now <- getMonotonicTimeNSec
            modifyMVar_ stateVar (\st -> return (if dsStopping st then st else st { dsLastActivityNs = now }))
            _ <- forkIO $
              handleClient runner clientFd pid maxJobs warmEntries repo bootCache sem stateVar
                `finally` c_ghcd_close_fd clientFd
            acceptLoop runner listenFd pid maxJobs idleMs warmEntries repo bootCache sem stateVar

handleClient
  :: CompilerJobRunner
  -> CInt
  -> Int
  -> Int
  -> Int
  -> FilePath
  -> PreloadedBootCache
  -> QSem
  -> MVar DaemonState
  -> IO ()
handleClient runner clientFd pid maxJobs warmEntries repo bootCache sem stateVar = do
  frameResult <- readFrame clientFd
  case frameResult of
    Left _ -> return ()
    Right (tag, payload)
      | tag == tagStatusReq -> do
          st <- readMVar stateVar
          _ <- writeFrame clientFd tagStatusResp (formatStatusJson pid maxJobs warmEntries st)
          return ()
      | tag == tagStopReq -> do
          now <- getMonotonicTimeNSec
          modifyMVar_ stateVar (\st -> return (st { dsStopping = True, dsLastActivityNs = now }))
          _ <- writeFrame clientFd tagStopResp (formatStopJson pid)
          return ()
      | tag == tagCompileReq ->
          case decodeCompileReq payload of
            Left why -> do
              let errBs = case encodeUtf8 ("jvm-unknown-java25-ghc: daemon protocol error: " ++ why ++ "\n") of
                    Right bs -> bs
                    Left _ -> BS.empty
              _ <- writeFrame clientFd tagCompileResp (encodeCompileResp 1 BS.empty errBs)
              return ()
            Right (clientCwd, rawArgv, stdinBytes) -> do
              let normArgv = normalizeDaemonArgv rawArgv
              (code, outBs, errBs) <- bracket_ (waitQSem sem) (signalQSem sem) $ do
                modifyMVar_ stateVar $ \st -> do
                  now <- getMonotonicTimeNSec
                  let active' = dsActiveJobs st + 1
                      peak' = max (dsPeakActiveJobs st) active'
                  return st
                    { dsActiveJobs = active'
                    , dsPeakActiveJobs = peak'
                    , dsLastActivityNs = now
                    }
                jobResult <- try (runner repo (Just bootCache) clientCwd normArgv stdinBytes)
                  :: IO (Either SomeException (Int, BS.ByteString, BS.ByteString, Bool))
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
              _ <- writeFrame clientFd tagCompileResp (encodeCompileResp code outBs errBs)
              return ()
      | otherwise -> return ()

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
                    else waitForDaemonSocket sockPath 1200

waitForDaemonSocket :: FilePath -> Int -> IO (Either String CInt)
waitForDaemonSocket sockPath 0 =
  return (Left ("timed out waiting for compiler daemon socket: " ++ sockPath))
waitForDaemonSocket sockPath attemptsLeft = do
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
  case connResult of
    Left why -> do
      hPutStrLn stderr ("jvm-unknown-java25-ghc: " ++ why)
      exitWith (ExitFailure 1)
    Right fd -> (`finally` c_ghcd_close_fd fd) $ do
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
