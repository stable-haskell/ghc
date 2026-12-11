-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Same-binary persistent compiler daemon for the unified STG\/MSTG driver.
--
-- One executable is both client and server, following
-- @docs/architecture/UNIFIED-DESIGN.md@ §4 and @TODO.md@ §5:
--
-- * @--daemon-serve@ runs the foreground server; @--daemon@ (or
--   @-fdaemon@) compiles through it, auto-spawning the server when the
--   socket is cold. @--daemon-status@ and @--daemon-stop@ speak the
--   status and stop tags. @--no-daemon@ forces a single process.
-- * The server listens on a @0600@ Unix socket inside a @0700@
--   uid-owned directory. A @flock@ on @\<socket\>.daemon.lock@ decides
--   which process is the server.
-- * Frames are length-prefixed. Request tags are compile @1@, status
--   @2@, stop @3@; response tags are @101@, @102@, @103@. A frame
--   larger than 256 MiB is refused.
-- * The compile request carries the client cwd, the normalized argv,
--   and stdin bytes when the argv contains a positional @-@. The
--   response carries the exit code, stdout, and stderr.
-- * Forwarded argv drops @-j@, @--jobs@, @-jsem@, and the daemon's own
--   flags. The server runs jobs on a bounded pool (@--daemon-cores@ is
--   read from the environment, default 4).
-- * Socket resolution is @--socket@, else @GHC_DAEMON_SOCKET@, else
--   @GHC_JVM_DAEMON_SOCKET@, else
--   @\/tmp\/ghc-daemon-\<uid\>/\<target\>/\<compiler-id\>/ghcd.sock@.
--   The compiler id is the validated epoch SHA (@GHC_DAEMON_EPOCH_SHA@,
--   else @GHC_JVM_EPOCH_SHA@) when one is configured, so a new epoch
--   moves the daemon to a disjoint socket with a cold cache
--   (See Note [Daemon epoch binding (INV-COMP-008)]).
-- * @--help@ and @--version@ never contact the daemon: callers check
--   'flagInfo' before 'daemonDispatch'.
-- * The warm state behind the job runner is a content-addressed
--   @H_mstg@ artifact cache ('MstgCache'); hits are reported as
--   @cache_hits@ in the status JSON.
-- * The @--lsp@, @--dap@, @--mcp@, @--emit-legacy-hi@, @--pkg-cas@ and
--   @--native-cpp@ modes are served in-process by this same binary
--   (no subprocess, no second AST hierarchy): 'dispatchProtocolMode'
--   routes each mode to its real implementation module.
--   See Note [Unified Ghcd Multi-Protocol Consolidation].
--
-- Flag spelling is owned by 'UnifiedCliFlags' and target identity by
-- 'UnifiedTargetSettings'; this module owns the socket, the frames, the
-- cache, and the client\/server loops. POSIX only, zero Python
-- (@INV-COMP-006@): sockets and locks are direct libc calls, and
-- directories use the @unix@ package. The server multiplexes one blocking
-- accept loop, one watchdog, and one thread per connection over 'forkIO',
-- and the check bounds clients with 'timeout': both binaries must link
-- the threaded RTS (@-threaded@), or handlers never run and bounds never
-- fire on a single-threaded RTS.
module UnifiedGhcdDaemon
  ( -- * Job runner
    MstgJobRunner
    -- * Server options
  , DaemonServeOptions (..)
  , defaultServeOptions
    -- * Dispatch
  , daemonDispatch
  , shouldUseDaemon
    -- * Socket paths
  , resolveDaemonSocket
  , defaultDaemonSocketPath
  , sanitizeSocketComponent
  , maxDaemonTargetLen
  , maxDaemonCompilerIdLen
  , epochShaLen
  , isValidEpochSha
  , resolveEpochSha
  , resolveDefaultCompilerId
  , defaultCompilerIdForExe
    -- * Argv handling
  , stripDaemonFlags
  , shouldBypassCache
  , hasStdinSource
    -- * Framing
  , tagCompileReq
  , tagStatusReq
  , tagStopReq
  , tagCompileResp
  , tagStatusResp
  , tagStopResp
  , maxFramePayloadBytes
  , encodeFrame
  , encodeCompileReq
  , decodeCompileReq
  , encodeCompileResp
  , decodeCompileResp
    -- * Warm H_mstg content-addressed cache
  , MstgCache
  , mstgCacheKey
  , mstgCacheKeyForPipeline
  , requestBackendLegs
  , checkWarmSessionEpoch
  , newMstgCache
  , lookupMstgCache
  , insertMstgCache
  , mstgCacheStats
    -- * Client and server
  , runDaemonServe
  , runDaemonClient
  , runDaemonStatus
  , runDaemonStop
    -- * Test seams
  , ensureSocketDir
  , formatStatusJson
    -- * Unified multi-protocol consolidation
  , dispatchProtocolMode
  , lspSmokeResponses
  , dapSmokeOk
  , mcpStatusSmoke
  , mcpMalformedSmoke
  , legacyHiSmoke
  , pkgCasSmokePack
  , nativeCppSmoke
    -- * Live binary dispatch over real stdio/file I/O
  , runLiveProtocolMode
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar
  , modifyMVar_
  , newMVar
  , readMVar
  )
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, SomeException, bracket_, finally, try)
import Control.Monad (when)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (chr, isDigit, isSpace, ord, toLower)
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64, Word8)
import Foreign.C.String (CString, withCString)
import Data.Int (Int64)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (poke, pokeByteOff)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (getCurrentDirectory, makeAbsolute)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.IO
  ( BufferMode (..)
  , Handle
  , hFlush
  , hIsEOF
  , hPutStrLn
  , hSetBuffering
  , stderr
  , stdin
  , stdout
  )
import System.Posix.Directory (createDirectory)
import System.Posix.Files
  ( fileMode
  , fileOwner
  , getFileStatus
  , groupExecuteMode
  , groupReadMode
  , groupWriteMode
  , nullFileMode
  , otherExecuteMode
  , otherReadMode
  , otherWriteMode
  , ownerExecuteMode
  , ownerReadMode
  , ownerWriteMode
  , setFileMode
  , unionFileModes
  )
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, openFd)
import System.Posix.Process (getProcessID)
import System.Posix.Types (Fd (..), UserID)
import System.Posix.User (getEffectiveUserID)
import System.Process
  ( ProcessHandle
  , StdStream (..)
  , close_fds
  , createProcess
  , create_group
  , env
  , new_session
  , proc
  , std_err
  , std_in
  , std_out
  )
import MstgTotal (hexDigitChar)
import Text.Read (readMaybe)

import UnifiedCliFlags (CliFlags (..), DaemonMode (..), daemonProtocolConflict, protocolModeCount)
import UnifiedTargetSettings (TargetTriple, ghcInfoFields, targetProgramName)

-- Multi-protocol consolidation imports: every mode dispatches to its
-- real implementation module (no duplicate or mock ASTs).
-- See Note [Unified Ghcd Multi-Protocol Consolidation].
import GHC.Driver.Daemon (ghcdVersion, mcpProtocolVersion)
import GreenCst (Assoc (..))
import IncrementalChecker (Decl (..), SigStatus (..))
import LspServer (ServerState (..), handleJson, newServer)
import SidecarShard (emptyIndex, epochSize)
import qualified GhcdDapEngine as Dap
import qualified GhcdDapJson as DapJson
import GhcdMcpEpoch (newStore)
import qualified GhcdMcpJson as MJ
import GhcdMcpTools (toolNames)
import qualified GhcdMcpJsonRpc as Mcp
import qualified LegacyHiProjector as LegacyHi
import RealGhcHi (GhcIfaceError (..), renderGhcIfaceError)
import WayDynShim (planDynTooShim, planDynTooShimForEpoch, standardDynTooPaths)
import GHC.Driver.Backend (UnifiedBackend, parseBackend, resolveBackendForTarget)
import UnifiedBackendPipeline
  ( checkPipelineEpochAgreement
  , pipelineEpochSha
  , resolveBackendFlag
  , sortUnifiedBackends
  )
import WayErasure (LegacyWay (..), acceptDynamicToo, checkWayCompatible)
import NativeHsCpp (cppPreprocess, defaultCppConfig)
import NativeUnlit (unlit)
import PkgCasFormat (PkgCasUnit (..))
import PkgCasHash (sha256)
import PkgCasReader (MmapMode (..), closePack, openPkgCas, verifyPackFull)
import PkgCasWriter (buildPkgCas)

-- | Directory-safe target name for the socket path: the canonical
-- @"Target platform"@ triple from 'ghcInfoFields', falling back to the
-- bound program name.
targetDirName :: TargetTriple -> String
targetDirName t = case lookup "Target platform" (ghcInfoFields t) of
  Just s | not (null s) -> s
  _ -> targetProgramName t

-- ------------------------------------------------------------ libc FFI
-- Direct POSIX socket/lock calls: @network@ is not a dependency, and
-- the curated C helpers live in another driver's directory.

foreign import ccall safe "socket" c_socket :: CInt -> CInt -> CInt -> IO CInt

foreign import ccall safe "bind" c_bind :: CInt -> Ptr Word8 -> Word32 -> IO CInt

foreign import ccall safe "listen" c_listen :: CInt -> CInt -> IO CInt

foreign import ccall safe "accept" c_accept :: CInt -> Ptr Word8 -> Ptr Word32 -> IO CInt

foreign import ccall safe "connect" c_connect :: CInt -> Ptr Word8 -> Word32 -> IO CInt

foreign import ccall safe "read" c_read :: CInt -> Ptr Word8 -> CSize -> IO Int64

foreign import ccall safe "write" c_write :: CInt -> Ptr Word8 -> CSize -> IO Int64

foreign import ccall safe "close" c_close :: CInt -> IO CInt

foreign import ccall safe "flock" c_flock :: CInt -> CInt -> IO CInt

foreign import ccall safe "unlink" c_unlink :: CString -> IO CInt

afUnix :: CInt
afUnix = 1

sockStream :: CInt
sockStream = 1

lockEx :: CInt
lockEx = 2

lockExNb :: CInt
lockExNb = 6

-- ------------------------------------------------------------ UTF-8 codec
-- Minimal strict codec so frames never depend on a text package.

-- | Encode a 'String' as UTF-8. Unpaired surrogates and out-of-range
-- code points become U+FFFD; everything else round-trips.
encodeUtf8String :: String -> ByteString
encodeUtf8String = BS.pack . concatMap encodeChar
  where
    encodeChar :: Char -> [Word8]
    encodeChar c
      | n < 0x80 = [fromIntegral n]
      | n < 0x800 =
          [ 0xC0 .|. fromIntegral (n `shiftR` 6)
          , 0x80 .|. fromIntegral (n .&. 0x3F)
          ]
      | n < 0x10000
      , n < 0xD800 || n >= 0xE000 =
          [ 0xE0 .|. fromIntegral (n `shiftR` 12)
          , 0x80 .|. fromIntegral ((n `shiftR` 6) .&. 0x3F)
          , 0x80 .|. fromIntegral (n .&. 0x3F)
          ]
      | n >= 0x10000 && n <= 0x10FFFF =
          [ 0xF0 .|. fromIntegral (n `shiftR` 18)
          , 0x80 .|. fromIntegral ((n `shiftR` 12) .&. 0x3F)
          , 0x80 .|. fromIntegral ((n `shiftR` 6) .&. 0x3F)
          , 0x80 .|. fromIntegral (n .&. 0x3F)
          ]
      | otherwise = [0xEF, 0xBF, 0xBD]
      where
        n :: Word32
        n = fromIntegral (ord c)

-- | Decode strict UTF-8. Overlong forms, surrogates, out-of-range
-- values, and truncated sequences are 'Left'.
decodeUtf8String :: ByteString -> Either String String
decodeUtf8String bs = go (BS.unpack bs)
  where
    go :: [Word8] -> Either String String
    go [] = Right []
    go (b : rest)
      | b < 0x80 = (chr (fromIntegral b) :) <$> go rest
      | b < 0xC2 = Left "invalid UTF-8 lead byte in daemon frame"
      | b < 0xE0 = two b rest
      | b < 0xF0 = three b rest
      | b < 0xF5 = four b rest
      | otherwise = Left "invalid UTF-8 lead byte in daemon frame"
    two b rest = case rest of
      (c1 : rest1)
        | isCont c1 ->
            (chr (fromIntegral ((fromIntegral b .&. (0x1F :: Word32)) `shiftL` 6 .|. contVal c1)) :)
              <$> go rest1
      _ -> Left "truncated 2-byte UTF-8 sequence in daemon frame"
    three b rest = case rest of
      (c1 : c2 : rest1)
        | isCont c1 && isCont c2 ->
            let n = (fromIntegral b .&. (0x0F :: Word32)) `shiftL` 12
                  .|. contVal c1 `shiftL` 6
                  .|. contVal c2
            in if n < 0x800 || (n >= 0xD800 && n < 0xE000)
              then Left "overlong or surrogate UTF-8 sequence in daemon frame"
              else (chr (fromIntegral n) :) <$> go rest1
      _ -> Left "truncated 3-byte UTF-8 sequence in daemon frame"
    four b rest = case rest of
      (c1 : c2 : c3 : rest1)
        | isCont c1 && isCont c2 && isCont c3 ->
            let n = (fromIntegral b .&. (0x07 :: Word32)) `shiftL` 18
                  .|. contVal c1 `shiftL` 12
                  .|. contVal c2 `shiftL` 6
                  .|. contVal c3
            in if n < 0x10000 || n > 0x10FFFF
              then Left "out-of-range 4-byte UTF-8 sequence in daemon frame"
              else (chr (fromIntegral n) :) <$> go rest1
      _ -> Left "truncated 4-byte UTF-8 sequence in daemon frame"
    isCont w = w .&. 0xC0 == 0x80
    contVal w = fromIntegral w .&. (0x3F :: Word32)

-- ------------------------------------------------------------ framing
-- Every frame on the wire is @tag(1) <> len(4, big-endian) <>
-- payload(len)@. Request tags are 1\/2\/3, responses 101\/102\/103.

-- | Compile request tag.
tagCompileReq :: Word8
tagCompileReq = 1

-- | Status request tag.
tagStatusReq :: Word8
tagStatusReq = 2

-- | Stop request tag.
tagStopReq :: Word8
tagStopReq = 3

-- | Compile response tag.
tagCompileResp :: Word8
tagCompileResp = 101

-- | Status response tag.
tagStatusResp :: Word8
tagStatusResp = 102

-- | Stop response tag.
tagStopResp :: Word8
tagStopResp = 103

-- | A frame payload larger than this is refused (256 MiB).
maxFramePayloadBytes :: Word32
maxFramePayloadBytes = 256 * 1024 * 1024

-- | Encode one frame: tag byte, big-endian length, payload.
encodeFrame :: Word8 -> ByteString -> ByteString
encodeFrame tag payload = BS.singleton tag <> putU32 (fromIntegral (BS.length payload)) <> payload

putU32 :: Word32 -> ByteString
putU32 w = BS.pack
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

getU32 :: ByteString -> Either String (Word32, ByteString)
getU32 bs
  | BS.length bs < 4 = Left "truncated u32 in daemon frame"
  | otherwise =
      let b0 = fromIntegral (BS.index bs 0) :: Word32
          b1 = fromIntegral (BS.index bs 1) :: Word32
          b2 = fromIntegral (BS.index bs 2) :: Word32
          b3 = fromIntegral (BS.index bs 3) :: Word32
          val = (b0 `shiftL` 24) + (b1 `shiftL` 16) + (b2 `shiftL` 8) + b3
      in Right (val, BS.drop 4 bs)

putChunk :: ByteString -> ByteString
putChunk bs = putU32 (fromIntegral (BS.length bs)) <> bs

getChunk :: ByteString -> Either String (ByteString, ByteString)
getChunk bs = do
  (len, rest) <- getU32 bs
  let n = fromIntegral len :: Int
  if n < 0 || BS.length rest < n
    then Left "truncated byte chunk in daemon frame"
    else Right (BS.take n rest, BS.drop n rest)

putStrChunk :: String -> ByteString
putStrChunk = putChunk . encodeUtf8String

getStrChunk :: ByteString -> Either String (String, ByteString)
getStrChunk bs = do
  (raw, rest) <- getChunk bs
  str <- decodeUtf8String raw
  Right (str, rest)

-- | Encode a compile request: argc, client cwd, argv, stdin bytes.
encodeCompileReq :: FilePath -> [String] -> ByteString -> ByteString
encodeCompileReq cwd argv stdinBytes =
  putU32 (fromIntegral (length argv))
    <> putStrChunk cwd
    <> BS.concat (map putStrChunk argv)
    <> putChunk stdinBytes

-- | Decode a compile request, rejecting trailing bytes.
decodeCompileReq :: ByteString -> Either String (FilePath, [String], ByteString)
decodeCompileReq bs0 = do
  (argcW, bs1) <- getU32 bs0
  let argc = fromIntegral argcW :: Int
  if argc < 0 || argc > 65536
    then Left "invalid argc in compile request"
    else do
      (cwd, bs2) <- getStrChunk bs1
      (argv, bs3) <- decodeArgs argc bs2
      (stdinBytes, bs4) <- getChunk bs3
      if not (BS.null bs4)
        then Left "trailing bytes in compile request"
        else Right (cwd, argv, stdinBytes)
  where
    decodeArgs :: Int -> ByteString -> Either String ([String], ByteString)
    decodeArgs 0 rest = Right ([], rest)
    decodeArgs k rest = do
      (arg, rest1) <- getStrChunk rest
      (more, rest2) <- decodeArgs (k - 1) rest1
      Right (arg : more, rest2)

-- | Encode a compile response: exit code, stdout, stderr.
encodeCompileResp :: Int -> ByteString -> ByteString -> ByteString
encodeCompileResp code outBytes errBytes =
  putU32 (fromIntegral (max 0 code)) <> putChunk outBytes <> putChunk errBytes

-- | Decode a compile response, rejecting trailing bytes.
decodeCompileResp :: ByteString -> Either String (Int, ByteString, ByteString)
decodeCompileResp bs0 = do
  (codeW, bs1) <- getU32 bs0
  (outBytes, bs2) <- getChunk bs1
  (errBytes, bs3) <- getChunk bs2
  if not (BS.null bs3)
    then Left "trailing bytes in compile response"
    else Right (fromIntegral codeW, outBytes, errBytes)

-- ------------------------------------------------------------ socket paths
-- Resolution order: @--socket@, @GHC_DAEMON_SOCKET@,
-- @GHC_JVM_DAEMON_SOCKET@ (backward-compatible alias), then the
-- target- and bindist-scoped default
-- @/tmp/ghc-daemon-<uid>/<target>/<compiler-id>/ghcd.sock@.

-- | Maximum sanitized @\<target\>@ length.
maxDaemonTargetLen :: Int
maxDaemonTargetLen = 24

-- | Maximum sanitized @\<compiler-id\>@ length (the default hash is 12
-- chars, leaving headroom for explicit ids).
maxDaemonCompilerIdLen :: Int
maxDaemonCompilerIdLen = 16

-- | Keep only path-safe characters: ASCII alphanumerics plus @-@, @_@
-- and @.@. Anything else (including @/@) becomes @_@ so an
-- environment value can never escape its directory level, then the
-- result is bounded to @maxLen@ chars. A result that is empty or
-- consists solely of dots becomes @"default"@.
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

-- | 64-bit FNV-1a over the input bytes, rendered as 16 lowercase hex
-- digits (deterministic, path-safe).
fnv1aHex16 :: ByteString -> String
fnv1aHex16 bs =
  let h = goB3 14695981039346656037 0
      step :: Word64 -> Word8 -> Word64
      step acc b = (acc `xor` fromIntegral b) * 1099511628211
      -- Totality (INV-QUAL-004): explicit strict tail recursion over
      -- the byte indices (identical digest to the retired strict
      -- library fold on every input).
      goB3 :: Word64 -> Int -> Word64
      goB3 acc i
        | i >= BS.length bs = acc
        | otherwise =
            let acc' = step acc (BS.index bs i)
             in acc' `seq` goB3 acc' (i + 1)
  in [hexDigit ((h `shiftR` s) .&. 0xf) | s <- [60, 56 .. 0]]
  where
    hexDigit :: Word64 -> Char
    -- See Note [Total indexing over guarded lists] in MstgTotal: the
    -- masked nibble is provably 0..15; the fallback is unreachable.
    hexDigit n = case hexDigitChar (fromIntegral n) of
      Just c -> c
      Nothing -> '?'

-- Note [Daemon epoch binding (INV-COMP-008)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The daemon socket path and the warm @H_mstg@ cache key both flow
-- through the compiler id, and the compiler id is epoch-bound: when a
-- valid epoch SHA is configured ('resolveEpochSha':
-- @GHC_DAEMON_EPOCH_SHA@, else the @GHC_JVM_EPOCH_SHA@ bootstrap
-- receipt alias), it IS the compiler id, taking precedence even over
-- an explicit @GHC_DAEMON_COMPILER_ID@ pin. A compiler\/RTS upgrade
-- therefore moves the daemon to a disjoint socket path with a cold
-- cache: a stale server can never serve a new epoch, and stale cache
-- entries can never be reused (fail closed by construction; the
-- orphaned server idles out via the watchdog). Without a configured
-- epoch the legacy executable-path hash applies unchanged, so
-- epoch-unaware setups keep their exact historical paths.
--
-- See Note [Daemon epoch binding (INV-COMP-008)] at 'epochShaLen',
-- 'isValidEpochSha', 'resolveEpochSha' and 'resolveDefaultCompilerId'.

-- Note [W288 Warm Session Pipeline Epoch Binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The socket epoch binds a daemon process; the pipeline fingerprint
-- binds what that process may serve. Every compile request now
-- extracts the backend legs it names ('requestBackendLegs', through
-- the 'UnifiedBackendPipeline' registry resolvers), fingerprints the
-- dispatch ('pipelineEpochSha'), and folds that fingerprint into the
-- warm-cache key ('mstgCacheKeyForPipeline'), so an entry warmed
-- under one dispatch shape is invisible to a request naming another.
-- When the session compiler id is itself a valid epoch SHA (see Note
-- [Daemon epoch binding (INV-COMP-008)]), 'handleClient' additionally
-- refuses any request whose legs fingerprint differently
-- ('checkPipelineEpochAgreement'): a pinned warm session fails
-- closed with the mismatch named instead of serving cross-pipeline
-- artifacts. Sessions without a valid epoch pin keep serving, still
-- keyed by fingerprint. 'checkWarmSessionEpoch' exposes the same
-- gate for callers that pin an epoch explicitly, and
-- 'WayDynShim.planDynTooShimForEpoch' applies the epoch shape before
-- planning warm-session legacy links.
-- See Note [W288 Warm Session Pipeline Epoch Binding].

-- | Length of a validated daemon epoch SHA: 16 lowercase hex chars (a
-- truncated SHA-256 over the compiler\/RTS fingerprints, minted by the
-- bootstrap receipt).
-- See Note [Daemon epoch binding (INV-COMP-008)].
epochShaLen :: Int
epochShaLen = 16

-- | True only for exact epoch SHAs: 16 lowercase hex chars and nothing
-- else. Uppercase, @sha256:@ prefixes, truncated, over-long, and empty
-- spellings all refuse.
-- See Note [Daemon epoch binding (INV-COMP-008)].
isValidEpochSha :: String -> Bool
isValidEpochSha s = length s == epochShaLen && all isHexLower s
  where
    isHexLower c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | The active daemon epoch SHA, if one is configured and valid:
-- @GHC_DAEMON_EPOCH_SHA@ wins over @GHC_JVM_EPOCH_SHA@; absent or
-- malformed values are skipped (never crash, never a partial prefix).
-- See Note [Daemon epoch binding (INV-COMP-008)].
resolveEpochSha :: IO (Maybe String)
resolveEpochSha = do
  daemonEpoch <- lookupEnv "GHC_DAEMON_EPOCH_SHA"
  jvmEpoch <- lookupEnv "GHC_JVM_EPOCH_SHA"
  return (firstValid [daemonEpoch, jvmEpoch])
  where
    firstValid [] = Nothing
    firstValid (Nothing : rest) = firstValid rest
    firstValid (Just raw : rest) =
      let cleaned = trim raw
      in if isValidEpochSha cleaned then Just cleaned else firstValid rest

-- | Default compiler id for an executable path: the 12-char FNV-1a
-- prefix of its UTF-8 bytes, or @"default"@ when the path is empty.
defaultCompilerIdForExe :: FilePath -> String
defaultCompilerIdForExe exePath
  | null exePath = "default"
  | otherwise = take 12 (fnv1aHex16 (encodeUtf8String exePath))

-- | Resolve the default compiler id: the validated epoch SHA when one
-- is configured (unshadowable, even by @GHC_DAEMON_COMPILER_ID@),
-- otherwise @GHC_DAEMON_COMPILER_ID@ when set, otherwise the
-- executable-path hash, otherwise @"default"@.
-- See Note [Daemon epoch binding (INV-COMP-008)].
resolveDefaultCompilerId :: IO String
resolveDefaultCompilerId = do
  epoch <- resolveEpochSha
  case epoch of
    Just sha -> return sha
    Nothing -> do
      cidEnv <- lookupEnv "GHC_DAEMON_COMPILER_ID"
      case cidEnv of
        Just raw | not (null (trim raw)) ->
          return (sanitizeSocketComponent maxDaemonCompilerIdLen (trim raw))
        _ -> do
          exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
          case exeResult of
            Left _ -> return "default"
            Right exePath ->
              let cid = defaultCompilerIdForExe exePath
              in return (if null cid then "default" else cid)

-- | Target- and bindist-scoped default daemon socket path, so two
-- ordinary daemons for different targets stay apart:
-- @/tmp/ghc-daemon-\<uid\>/\<target\>/\<compiler-id\>/ghcd.sock@.
defaultDaemonSocketPath :: Int -> String -> String -> FilePath
defaultDaemonSocketPath uid target compilerId =
  "/tmp/ghc-daemon-" ++ show uid </> target </> compilerId </> "ghcd.sock"

-- | Resolve the Unix socket path for a target.
resolveDaemonSocket :: Maybe FilePath -> TargetTriple -> IO FilePath
resolveDaemonSocket (Just path) _ = return path
resolveDaemonSocket Nothing target = do
  daemonSock <- lookupEnv "GHC_DAEMON_SOCKET"
  case daemonSock of
    Just p | not (null (trim p)) -> return (trim p)
    _ -> do
      jvmSock <- lookupEnv "GHC_JVM_DAEMON_SOCKET"
      case jvmSock of
        Just p | not (null (trim p)) -> return (trim p)
        _ -> do
          targetEnv <- lookupEnv "GHC_DAEMON_TARGET"
          uid <- getEffectiveUserID
          cid <- resolveDefaultCompilerId
          let rawT = maybe "" trim targetEnv
              t | null rawT = sanitizeSocketComponent maxDaemonTargetLen (targetDirName target)
                | otherwise = sanitizeSocketComponent maxDaemonTargetLen rawT
              uidInt = fromIntegral uid :: Int
          return (defaultDaemonSocketPath uidInt t cid)

-- | Strip surrounding whitespace in one left-to-right pass per end
-- (was two whole-string 'reverse' allocations).
-- See Note [B3 Mstg Omni Perf].
trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace

-- ------------------------------------------------------------ argv handling

-- | True when the client asked for a fresh compile: @--regen-codegen@
-- anywhere in the raw request argv bypasses the warm @H_mstg@ cache
-- lookup (the entry is still refreshed on success). @--reuse-abi@
-- needs no predicate: it names the default warm-cache behavior.
shouldBypassCache :: [String] -> Bool
shouldBypassCache = any (== "--regen-codegen")

-- | Strip nested parallelism flags (@-j@, @-j\<N\>@, @--jobs@,
-- @--jobs=\<N\>@, @-jsem \<name\>@, @-jsem=\<name\>@) and daemon routing
-- flags from a forwarded @argv@ so inner compilations stay
-- single-worker inside the daemon's bounded pool.
stripDaemonFlags :: [String] -> [String]
stripDaemonFlags [] = []
stripDaemonFlags ("--daemon" : rest) = stripDaemonFlags rest
stripDaemonFlags ("-fdaemon" : rest) = stripDaemonFlags rest
stripDaemonFlags ("-daemon" : rest) = stripDaemonFlags rest
stripDaemonFlags ("--no-daemon" : rest) = stripDaemonFlags rest
stripDaemonFlags ("--daemon-serve" : rest) = stripDaemonFlags rest
stripDaemonFlags ("--daemon-status" : rest) = stripDaemonFlags rest
stripDaemonFlags ("--daemon-stop" : rest) = stripDaemonFlags rest
stripDaemonFlags ("--stop-daemon" : rest) = stripDaemonFlags rest
stripDaemonFlags ("--socket" : _ : rest) = stripDaemonFlags rest
stripDaemonFlags ["--socket"] = []
stripDaemonFlags ("-jsem" : _ : rest) = stripDaemonFlags rest
stripDaemonFlags ["-jsem"] = []
stripDaemonFlags ("-j" : next : rest)
  | not (null next) && all isDigit next = stripDaemonFlags rest
  | otherwise = stripDaemonFlags (next : rest)
stripDaemonFlags ["-j"] = []
stripDaemonFlags ("--jobs" : next : rest)
  | not (null next) && all isDigit next = stripDaemonFlags rest
  | otherwise = stripDaemonFlags (next : rest)
stripDaemonFlags ["--jobs"] = []
stripDaemonFlags (arg : rest)
  | "--socket=" `isPrefixOf` arg = stripDaemonFlags rest
  | "-jsem=" `isPrefixOf` arg = stripDaemonFlags rest
  | "--jobs=" `isPrefixOf` arg = stripDaemonFlags rest
  | "-j" `isPrefixOf` arg && length arg > 2 && all isDigit (drop 2 arg) =
      stripDaemonFlags rest
  | otherwise = arg : stripDaemonFlags rest

-- | True only when a positional @-@ (stdin input source) is present,
-- skipping option operands such as @--mstg-out -@, @-o \<file\>@ or
-- @--socket \<path\>@.
hasStdinSource :: [String] -> Bool
hasStdinSource [] = False
hasStdinSource ("--mstg-out" : _ : rest) = hasStdinSource rest
hasStdinSource ("--jstg-out" : _ : rest) = hasStdinSource rest
hasStdinSource ("--ghc-settings" : _ : rest) = hasStdinSource rest
hasStdinSource ("--socket" : _ : rest) = hasStdinSource rest
hasStdinSource ("-o" : _ : rest) = hasStdinSource rest
hasStdinSource ("-x" : _ : rest) = hasStdinSource rest
hasStdinSource ("-" : _) = True
hasStdinSource (_ : rest) = hasStdinSource rest

-- ------------------------------------------------------------ environment

-- | Decide from the environment whether a plain invocation should use
-- the daemon. Explicit mode flags always win: only 'DaemonNone' consults
-- the environment. @GHC_NO_DAEMON@\/@GHC_JVM_NO_DAEMON@ (non-empty and
-- not @"0"@) force a single process even when
-- @GHC_USE_DAEMON@\/@GHC_JVM_USE_DAEMON@ opt in.
shouldUseDaemon :: DaemonMode -> IO Bool
shouldUseDaemon mode = case mode of
  DaemonClient -> return True
  DaemonNone -> do
    noDaemon1 <- lookupEnv "GHC_NO_DAEMON"
    noDaemon2 <- lookupEnv "GHC_JVM_NO_DAEMON"
    useDaemon1 <- lookupEnv "GHC_USE_DAEMON"
    useDaemon2 <- lookupEnv "GHC_JVM_USE_DAEMON"
    let disabled = isNoDaemon noDaemon1 || isNoDaemon noDaemon2
        enabled = isUseDaemon useDaemon1 || isUseDaemon useDaemon2
    return (enabled && not disabled)
  _ -> return False
  where
    isNoDaemon :: Maybe String -> Bool
    isNoDaemon Nothing = False
    isNoDaemon (Just s) =
      let t = trim s
      in not (null t) && t /= "0"
    isUseDaemon :: Maybe String -> Bool
    isUseDaemon Nothing = False
    -- See Note [B3 Mstg Omni Perf]: direct case match (was a
    -- freshly allocated lowercased copy plus a list scan).
    isUseDaemon (Just s) = case map toLower (trim s) of
      "1" -> True
      "true" -> True
      "yes" -> True
      "on" -> True
      _ -> False

-- | Bounded worker pool size: explicit value, else
-- @GHC_DAEMON_CORES@, else @GHC_JVM_DAEMON_CORES@, else 4.
resolveCores :: Maybe Int -> IO Int
resolveCores (Just n) = return (max 1 n)
resolveCores Nothing = do
  envCores <- lookupEnv "GHC_DAEMON_CORES"
  jvmCores <- lookupEnv "GHC_JVM_DAEMON_CORES"
  case envCores >>= readMaybe . trim of
    Just n | n > 0 -> return n
    _ -> case jvmCores >>= readMaybe . trim of
      Just n | n > 0 -> return n
      _ -> return 4

-- | Idle timeout in milliseconds: explicit value, else
-- @GHC_DAEMON_IDLE_MS@, else @GHC_DAEMON_IDLE_SECS@ seconds, else
-- @GHC_JVM_DAEMON_IDLE_MS@, else 300000 (300 s, @TODO.md@ §4).
resolveIdleMs :: Maybe Int -> IO Int
resolveIdleMs (Just ms) = return (max 100 ms)
resolveIdleMs Nothing = do
  envMs <- lookupEnv "GHC_DAEMON_IDLE_MS"
  envSecs <- lookupEnv "GHC_DAEMON_IDLE_SECS"
  jvmMs <- lookupEnv "GHC_JVM_DAEMON_IDLE_MS"
  case envMs >>= readMaybe . trim of
    Just ms | ms > 0 -> return ms
    _ -> case envSecs >>= readMaybe . trim of
      Just s | s > 0 -> return (s * 1000)
      _ -> case jvmMs >>= readMaybe . trim of
        Just ms | ms > 0 -> return ms
        _ -> return 300000

-- ------------------------------------------------------------ socket I/O

-- | Build a @sockaddr_un@ (family word plus NUL-terminated path) in a
-- 128-byte scratch buffer. Returns the address length for bind\/connect.
-- Paths longer than 104 bytes are rejected so the address fits both
-- Linux (108) and macOS (104) layouts.
pokeSockAddrUnix :: Ptr Word8 -> FilePath -> IO (Either String Word32)
pokeSockAddrUnix buf path = do
  let pathBs = encodeUtf8String path
  if BS.length pathBs > 104
    then return (Left ("daemon socket path too long: " ++ path))
    else do
      pokeByteOff buf 0 (1 :: Word8)
      pokeByteOff buf 1 (0 :: Word8)
      BS.useAsCStringLen pathBs $ \(src, len) -> do
        copyBytes (buf `plusPtr` 2) (castPtr src) len
        pokeByteOff buf (2 + len) (0 :: Word8)
        return (Right (fromIntegral (2 + len + 1)))

-- | Open one @AF_UNIX@ stream socket, or 'Left' on failure.
openUnixSocket :: IO (Either String CInt)
openUnixSocket = do
  fd <- c_socket afUnix sockStream 0
  if fd < 0
    then return (Left "cannot create unix domain socket")
    else return (Right fd)

-- | Quietly close a file descriptor, ignoring errors.
closeQuiet :: CInt -> IO ()
closeQuiet fd = do
  _ <- c_close fd
  return ()

-- | Listen on a Unix socket path. Any stale socket file left by a dead
-- server is unlinked first (callers hold the daemon lock, so no live
-- server can own the path). The socket is chmodded to @0600@.
unixListen :: FilePath -> IO (Either String CInt)
unixListen path = do
  sockResult <- openUnixSocket
  case sockResult of
    Left why -> return (Left why)
    Right fd -> allocaBytes 128 $ \addrBuf -> do
      addrResult <- pokeSockAddrUnix addrBuf path
      case addrResult of
        Left why -> closeQuiet fd >> return (Left why)
        Right addrLen -> do
          _ <- withCString path c_unlink
          bindRc <- c_bind fd addrBuf addrLen
          if bindRc /= 0
            then closeQuiet fd >> return (Left ("cannot bind daemon socket: " ++ path))
            else do
              listenRc <- c_listen fd 128
              if listenRc /= 0
                then closeQuiet fd >> return (Left ("cannot listen on daemon socket: " ++ path))
                else do
                  modeResult <- try (setFileMode path ownerModes) :: IO (Either IOException ())
                  case modeResult of
                    Left _ -> closeQuiet fd >> return (Left ("cannot chmod daemon socket: " ++ path))
                    Right () -> return (Right fd)
  where
    -- Totality (INV-QUAL-004): the two mode bits unioned directly
    -- (identical mode to the retired partial 'foldr1' on this
    -- two-element literal; no empty-list crash possible).
    ownerModes = unionFileModes ownerReadMode ownerWriteMode

-- | Connect to a Unix socket path.
unixConnect :: FilePath -> IO (Either String CInt)
unixConnect path = do
  sockResult <- openUnixSocket
  case sockResult of
    Left why -> return (Left why)
    Right fd -> allocaBytes 128 $ \addrBuf -> do
      addrResult <- pokeSockAddrUnix addrBuf path
      case addrResult of
        Left why -> closeQuiet fd >> return (Left why)
        Right addrLen -> do
          connRc <- c_connect fd addrBuf addrLen
          if connRc /= 0
            then closeQuiet fd >> return (Left ("cannot connect to daemon socket: " ++ path))
            else return (Right fd)

-- | Accept one client connection (blocking).
unixAccept :: CInt -> IO (Either String CInt)
unixAccept listenFd = allocaBytes 128 $ \addrBuf ->
  alloca $ \lenPtr -> do
    poke lenPtr (128 :: Word32)
    fd <- c_accept listenFd addrBuf lenPtr
    if fd < 0
      then return (Left "daemon accept failed")
      else return (Right fd)

-- | Read exactly @n@ bytes (chunked so large frames never sit on the
-- C stack), or 'Left' on error or EOF.
readExact :: CInt -> Int -> IO (Either String ByteString)
readExact _ n | n < 0 = return (Left "negative read length in daemon frame")
readExact _ 0 = return (Right BS.empty)
readExact fd n = allocaBytes chunkSize (go [] n)
  where
    chunkSize = 65536
    go :: [ByteString] -> Int -> Ptr Word8 -> IO (Either String ByteString)
    go acc remaining buf
      | remaining <= 0 = return (Right (BS.concat (reverse acc)))
      | otherwise = do
          let want = min remaining chunkSize
          rc <- c_read fd buf (fromIntegral want)
          if rc < 0
            then return (Left "failed to read daemon frame payload")
            else if rc == 0
              then return (Left "unexpected EOF in daemon frame")
              else do
                piece <- BS.packCStringLen (castPtr buf, fromIntegral rc)
                go (piece : acc) (remaining - fromIntegral rc) buf

-- | Write every byte of a buffer, or 'Left' on error.
writeAll :: CInt -> ByteString -> IO (Either String ())
writeAll fd bs = BS.useAsCStringLen bs $ \(ptr, len) -> go (castPtr ptr) len
  where
    go :: Ptr Word8 -> Int -> IO (Either String ())
    go _ 0 = return (Right ())
    go p remaining = do
      rc <- c_write fd p (fromIntegral remaining)
      if rc <= 0
        then return (Left "failed to write daemon frame")
        else go (p `plusPtr` fromIntegral rc) (remaining - fromIntegral rc)

-- | Write one tagged frame, refusing payloads over 256 MiB.
writeFrame :: CInt -> Word8 -> ByteString -> IO (Either String ())
writeFrame fd tag payload
  | fromIntegral (BS.length payload) > maxFramePayloadBytes =
      return (Left "daemon frame exceeds maximum payload size")
  | otherwise = do
      hdrResult <- writeAll fd (encodeFrame tag payload)
      case hdrResult of
        Left why -> return (Left why)
        Right () -> return (Right ())

-- | Read one tagged frame, refusing declared lengths over 256 MiB.
readFrame :: CInt -> IO (Either String (Word8, ByteString))
readFrame fd = do
  hdrResult <- readExact fd 5
  case hdrResult of
    Left why -> return (Left why)
    Right hdr ->
      let tag = BS.index hdr 0
          len = frameLen hdr
      in if len > maxFramePayloadBytes
        then return (Left "daemon frame exceeds maximum payload size")
        else do
          bodyResult <- readExact fd (fromIntegral len)
          case bodyResult of
            Left why -> return (Left why)
            Right body -> return (Right (tag, body))
  where
    frameLen hdr =
      let b0 = fromIntegral (BS.index hdr 1) :: Word32
          b1 = fromIntegral (BS.index hdr 2) :: Word32
          b2 = fromIntegral (BS.index hdr 3) :: Word32
          b3 = fromIntegral (BS.index hdr 4) :: Word32
      in (b0 `shiftL` 24) + (b1 `shiftL` 16) + (b2 `shiftL` 8) + b3

-- ------------------------------------------------------------ secure dirs
-- The socket lives in a @0700@ uid-owned directory; the socket file
-- itself is @0600@ (see 'unixListen').

-- | Ensure the socket's parent directory hierarchy exists with @0700@
-- uid-owned directories, creating missing ancestors. Only the socket's
-- own directory is policed: pre-existing system ancestors (such as
-- @\/tmp@) are left alone, while every created level gets @0700@.
-- Returns 'False' when the socket directory is not uid-owned, is
-- group\/world-accessible, or cannot be created.
ensureSocketDir :: FilePath -> IO Bool
ensureSocketDir sockPath = do
  -- Totality (INV-QUAL-004): narrowed 'IOException' (uid lookup,
  -- status probes, and mode-pinned directory creation are all plain
  -- file I\/O).
  result <- try go :: IO (Either IOException Bool)
  case result of
    Left _ -> return False
    Right ok -> return ok
  where
    go = do
      euid <- getEffectiveUserID
      let dir = takeDirectory sockPath
      deepest <- deepestExisting dir
      mapM_ (createDirectoryWith ownerDirModes) (missingChain deepest dir)
      checkDir euid dir
    -- | Nearest existing ancestor (the filesystem root always exists).
    deepestExisting :: FilePath -> IO FilePath
    deepestExisting d = do
      exists <- doesDirExist d
      if exists
        then return d
        else
          let p = takeDirectory d
          in if p == d then return d else deepestExisting p
    -- | Levels from (exclusive) base down to (inclusive) target.
    missingChain :: FilePath -> FilePath -> [FilePath]
    missingChain base target
      | base == target = []
      | otherwise = missingChain base (takeDirectory target) ++ [target]
    createDirectoryWith mode p = createDirectory p mode
    checkDir euid dir = do
      st <- getFileStatus dir
      let owned = fileOwner st == euid
          locked = (fileMode st .&. groupOtherModes) == nullFileMode
      return (owned && locked)
    -- Totality (INV-QUAL-004): the mode bits unioned directly
    -- (identical modes to the retired partial 'foldr1' on these
    -- non-empty literals; no empty-list crash possible).
    ownerDirModes =
      unionFileModes ownerReadMode
        (unionFileModes ownerWriteMode ownerExecuteMode)
    groupOtherModes =
      unionFileModes groupReadMode
        (unionFileModes groupWriteMode
          (unionFileModes groupExecuteMode
            (unionFileModes otherReadMode
              (unionFileModes otherWriteMode otherExecuteMode))))
    doesDirExist :: FilePath -> IO Bool
    doesDirExist p = do
      r <- try (getFileStatus p >>= \st -> return (fileOwner st))
        :: IO (Either IOException UserID)
      case r of
        Left _ -> return False
        Right _ -> return True

-- ------------------------------------------------------------ warm H_mstg cache
-- A bounded content-addressed cache of successful compile artifacts
-- across daemon requests. The key (@H_mstg@) is a 64-bit FNV-1a digest
-- of @(compilerId, target, clientCwd, normalized argv, stdin bytes)@:
-- a hit fires only when the effective request bytes match identically.
-- Memory hits serve in microseconds (one 'MVar' read) and are reported
-- as @cache_hits@ in the status JSON. Entries larger than the whole
-- budget are dropped; otherwise the oldest entries leave until both
-- bounds hold.

-- | Maximum cached artifacts (oldest-first eviction past this count).
maxMstgCacheEntries :: Int
maxMstgCacheEntries = 256

-- | Maximum total cached bytes (oldest-first eviction past this budget).
maxMstgCacheBytes :: Int
maxMstgCacheBytes = 128 * 1024 * 1024

-- | One cached successful compilation: exit code plus the response
-- payloads, with the last-use timestamp for eviction.
data MstgCacheEntry = MstgCacheEntry
  { mceCode :: !Int
  , mceOut :: !ByteString
  , mceErr :: !ByteString
  , mceUsedNs :: !Word64
  }

-- | The bounded cache index plus the cumulative hit counter.
data MstgCache = MstgCache
  { mcEntries :: !(Map.Map String MstgCacheEntry)
  , mcBytes :: !Int
  , mcHits :: !Int
  }

-- | Content key for one compile request: 16 lowercase hex digits of
-- the FNV-1a digest over the request identity.
mstgCacheKey :: String -> String -> FilePath -> [String] -> ByteString -> String
mstgCacheKey compilerId target clientCwd argv stdinBytes =
  fnv1aHex16 (BS.concat
    [ encodeUtf8String compilerId, BS.singleton 0
    , encodeUtf8String target, BS.singleton 0
    , encodeUtf8String clientCwd, BS.singleton 0
    , encodeUtf8String (unlines argv), BS.singleton 0
    , stdinBytes
    ])

-- | Backend legs named by one request argv, in canonical registry
-- order. Candidates are bare tokens plus the operands of @--backend@
-- and @--target@ (separate or @=@ form); each resolves through the
-- registry exactly as 'UnifiedBackendPipeline.parseBackendTargetsStrict'
-- resolves it (backend name, then target spelling, then @-f@ switch).
-- Tokens that resolve to no leg (file names, ordinary flags) are
-- ignored, so the result is the request's pipeline shape, never a
-- guess at the target. See Note [W288 Warm Session Pipeline Epoch Binding].
requestBackendLegs :: [String] -> [UnifiedBackend]
requestBackendLegs argv =
  sortUnifiedBackends [leg | tok <- candidateTokens argv, Just leg <- [resolveToken tok]]
  where
    candidateTokens [] = []
    candidateTokens ("--backend" : tok : rest) = tok : candidateTokens rest
    candidateTokens ("--target" : tok : rest) = tok : candidateTokens rest
    candidateTokens (arg : rest)
      | "--backend=" `isPrefixOf` arg = drop 10 arg : candidateTokens rest
      | "--target=" `isPrefixOf` arg = drop 9 arg : candidateTokens rest
      | otherwise = arg : candidateTokens rest
    resolveToken tok = case parseBackend tok of
      Right leg -> Just leg
      Left _err -> case resolveBackendForTarget tok of
        Right leg -> Just leg
        Left _targetErr -> case resolveBackendFlag tok of
          Right leg -> Just leg
          Left _flagErr -> Nothing

-- | Pipeline-bound content key for one compile request: the
-- 'mstgCacheKey' identity with the pipeline epoch fingerprint folded
-- in first, so a warm entry minted under one dispatch shape can
-- never be served to a request naming another. See Note [W288 Warm
-- Session Pipeline Epoch Binding].
mstgCacheKeyForPipeline :: String -> String -> String -> FilePath -> [String] -> ByteString -> String
mstgCacheKeyForPipeline pipelineEpoch compilerId target clientCwd argv stdinBytes =
  fnv1aHex16 (BS.concat
    [ encodeUtf8String pipelineEpoch, BS.singleton 0
    , encodeUtf8String compilerId, BS.singleton 0
    , encodeUtf8String target, BS.singleton 0
    , encodeUtf8String clientCwd, BS.singleton 0
    , encodeUtf8String (unlines argv), BS.singleton 0
    , stdinBytes
    ])

-- | Bind one pinned warm-session epoch to one request argv: the legs
-- the request names must fingerprint to exactly the pinned epoch.
-- Fails closed when the request names no leg (no pipeline identity
-- to bind), when the pinned epoch is malformed, and on any mismatch,
-- returning the validated epoch on success. See Note [W288 Warm
-- Session Pipeline Epoch Binding].
checkWarmSessionEpoch :: String -> [String] -> Either String String
checkWarmSessionEpoch pinnedEpoch argv = case requestBackendLegs argv of
  [] ->
    Left
      "warm-session: request names no backend leg (refusing to bind a pipeline epoch to an unnamed dispatch)"
  legs -> case checkPipelineEpochAgreement pinnedEpoch legs of
    Left why -> Left why
    Right () -> Right pinnedEpoch

-- | An empty cache.
newMstgCache :: IO (MVar MstgCache)
newMstgCache = newMVar MstgCache
  { mcEntries = Map.empty
  , mcBytes = 0
  , mcHits = 0
  }

-- | Cache statistics: @(entries, bytes, hits)@.
mstgCacheStats :: MVar MstgCache -> IO (Int, Int, Int)
mstgCacheStats cacheVar = do
  cache <- readMVar cacheVar
  return (Map.size (mcEntries cache), mcBytes cache, mcHits cache)

-- | Look up one key. Hits bump recency and the hit counter.
lookupMstgCache :: MVar MstgCache -> String -> IO (Maybe (Int, ByteString, ByteString))
lookupMstgCache cacheVar key = modifyMVar cacheVar $ \cache ->
  case Map.lookup key (mcEntries cache) of
    Nothing -> return (cache, Nothing)
    Just entry -> do
      now <- getMonotonicTimeNSec
      let entry1 = entry { mceUsedNs = now }
          cache1 = cache
            { mcEntries = Map.insert key entry1 (mcEntries cache)
            , mcHits = mcHits cache + 1
            }
      return (cache1, Just (mceCode entry, mceOut entry, mceErr entry))

-- | Insert one successful compilation. Entries larger than the whole
-- budget are dropped; otherwise the entry lands and the oldest
-- entries leave until both bounds hold.
insertMstgCache :: MVar MstgCache -> String -> Int -> ByteString -> ByteString -> IO ()
insertMstgCache cacheVar key code outBs errBs = modifyMVar_ cacheVar $ \cache -> do
  now <- getMonotonicTimeNSec
  let entrySize = BS.length outBs + BS.length errBs
  if entrySize > maxMstgCacheBytes
    then return cache
    else do
      let (entries1, bytes1) = insertBounded key
            (MstgCacheEntry code outBs errBs now)
            (mcEntries cache) (mcBytes cache)
      return cache { mcEntries = entries1, mcBytes = bytes1 }

-- | Bounded insert, evicting oldest-first past either bound.
insertBounded :: String -> MstgCacheEntry
  -> Map.Map String MstgCacheEntry -> Int
  -> (Map.Map String MstgCacheEntry, Int)
insertBounded key entry entries bytes =
  let oldSize = maybe 0 entryBytes (Map.lookup key entries)
      entries1 = Map.insert key entry entries
      bytes1 = bytes - oldSize + entryBytes entry
  in evictToBounds entries1 bytes1
  where
    entryBytes e = BS.length (mceOut e) + BS.length (mceErr e)
    evictToBounds es bs
      | Map.size es <= maxMstgCacheEntries && bs <= maxMstgCacheBytes = (es, bs)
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
              (best, _) = Map.foldlWithKey' pick (k0, mceUsedNs e0) es
          in Just best
      where
        pick (_, bt) k e
          | mceUsedNs e < bt = (k, mceUsedNs e)
          | otherwise = (k, bt)

-- ------------------------------------------------------------ job runner
-- The daemon never compiles by itself: callers inject one callback
-- that runs a normalized compile in the server process. The 'Bool' in
-- the result reports pipeline-level warm reuse (folded into
-- @cache_hits@ alongside daemon cache hits).

-- | @runner clientCwd normalizedArgv stdinBytes@ returns @(exitCode,
-- stdoutBytes, stderrBytes, usedWarmState)@.
type MstgJobRunner =
  FilePath -> [String] -> ByteString -> IO (Int, ByteString, ByteString, Bool)

data DaemonState = DaemonState
  { dsActiveJobs :: !Int
  , dsPeakActiveJobs :: !Int
  , dsCompletedJobs :: !Int
  , dsCacheHits :: !Int
  , dsStopping :: !Bool
  , dsLastActivityNs :: !Word64
  }

-- | Server options: socket, pool bound, and idle timeout overrides.
-- 'Nothing' falls back to environment variables, then defaults.
data DaemonServeOptions = DaemonServeOptions
  { dsoSocket :: !(Maybe FilePath)
  , dsoCores :: !(Maybe Int)
  , dsoIdleMs :: !(Maybe Int)
  , dsoCompilerId :: !(Maybe String)
  } deriving (Show, Eq)

-- | Serve options with every override unset.
defaultServeOptions :: DaemonServeOptions
defaultServeOptions = DaemonServeOptions
  { dsoSocket = Nothing
  , dsoCores = Nothing
  , dsoIdleMs = Nothing
  , dsoCompilerId = Nothing
  }

-- | Canonical status JSON: @active_jobs@, @cache_hits@,
-- @completed_jobs@, @mstg_cache_entries@\/@mstg_cache_bytes@,
-- @max_jobs@, @peak_active_jobs@, @pid@, @status@, @target@,
-- @compiler_id@. @target@ is the full bindist program name
-- ('targetProgramName', e.g. @jvm-unknown-java25-ghc@), which is what
-- the acceptance legs match on.
formatStatusJson :: Int -> String -> String -> Int -> Int -> Int -> DaemonState -> ByteString
formatStatusJson pid target compilerId maxJobs cacheEntries cacheBytes st =
  encodeUtf8String (statusShow "")
  where
    -- See Note [B3 Mstg Omni Perf]: right-nested 'ShowS'
    -- composition (was a left-associated @(++)@ chain that rebuilt
    -- its prefix per field).
    statusShow =
      showString "{\"active_jobs\":"
        . shows (dsActiveJobs st)
        . showString ",\"cache_hits\":"
        . shows (dsCacheHits st)
        . showString ",\"compiler_id\":\""
        . showString compilerId
        . showString "\""
        . showString ",\"completed_jobs\":"
        . shows (dsCompletedJobs st)
        . showString ",\"max_jobs\":"
        . shows maxJobs
        . showString ",\"mstg_cache_bytes\":"
        . shows cacheBytes
        . showString ",\"mstg_cache_entries\":"
        . shows cacheEntries
        . showString ",\"peak_active_jobs\":"
        . shows (dsPeakActiveJobs st)
        . showString ",\"pid\":"
        . shows pid
        . showString ",\"status\":\"ok\""
        . showString ",\"target\":\""
        . showString target
        . showString "\""
        . showString "}\n"

formatStopJson :: Int -> ByteString
formatStopJson pid =
  encodeUtf8String ("{\"status\":\"stopping\",\"pid\":" ++ show pid ++ "}\n")

-- | Run the persistent compiler daemon server loop (@--daemon-serve@).
runDaemonServe :: TargetTriple -> DaemonServeOptions -> MstgJobRunner -> IO ()
runDaemonServe target opts runner = do
  sockPath <- makeAbsolute =<< resolveDaemonSocket (dsoSocket opts) target
  dirsOk <- ensureSocketDir sockPath
  when (not dirsOk) $ do
    hPutStrLn stderr ("unified-ghcd: daemon cannot create socket directory: " ++ takeDirectory sockPath)
    exitWith (ExitFailure 1)
  maxJobs <- resolveCores (dsoCores opts)
  idleMs <- resolveIdleMs (dsoIdleMs opts)
  compilerId <- case dsoCompilerId opts of
    Just cid | not (null (trim cid)) ->
      return (sanitizeSocketComponent maxDaemonCompilerIdLen (trim cid))
    _ -> resolveDefaultCompilerId
  lockFd <- openLockFd (sockPath ++ ".daemon.lock")
  case lockFd of
    Nothing -> exitWith ExitSuccess
    Just lock -> (`finally` closeFd lock) $ do
      -- Totality (INV-QUAL-004): intentionally 'SomeException' (pinned,
      -- never narrowed): a raw FFI lock call can also carry asynchronous
      -- exceptions, which are not 'IOException'.
      tryResult <- try (c_flock (fdToInt lock) lockExNb) :: IO (Either SomeException CInt)
      case tryResult of
        Left _ -> exitWith ExitSuccess
        Right rc
          | rc /= 0 -> exitWith ExitSuccess
          | otherwise -> serveHoldingLock sockPath maxJobs idleMs target compilerId runner
  where
    serveHoldingLock sockPath maxJobs idleMs tgt compilerId run = do
      listenResult <- unixListen sockPath
      listenFd <- case listenResult of
        Left why -> do
          hPutStrLn stderr ("unified-ghcd: daemon " ++ why)
          exitWith (ExitFailure 1)
        Right fd -> return fd
      let cleanupSocket = do
            closeQuiet listenFd
            _ <- withCString sockPath c_unlink
            return ()
      (`finally` cleanupSocket) $ do
        sem <- newQSem maxJobs
        cache <- newMstgCache
        now0 <- getMonotonicTimeNSec
        stateVar <- newMVar DaemonState
          { dsActiveJobs = 0
          , dsPeakActiveJobs = 0
          , dsCompletedJobs = 0
          , dsCacheHits = 0
          , dsStopping = False
          , dsLastActivityNs = now0
          }
        pid <- getProcessID
        let pidInt = fromIntegral pid :: Int
        _ <- forkIO (watchdog sockPath idleMs stateVar)
        acceptLoop run listenFd pidInt maxJobs idleMs tgt compilerId sem stateVar cache
        waitForActiveJobs stateVar

-- | Open (creating @0600@) a lock file, or 'Nothing' on failure.
openLockFd :: FilePath -> IO (Maybe Fd)
openLockFd path = do
  result <- try (openFd path ReadWrite (defaultFileFlags { creat = Just ownerFileMode }))
    :: IO (Either IOException Fd)
  case result of
    Left _ -> return Nothing
    Right fd -> return (Just fd)
  where
    -- Totality (INV-QUAL-004): the two mode bits unioned directly
    -- (identical mode to the retired partial 'foldr1' on this
    -- two-element literal; no empty-list crash possible).
    ownerFileMode = unionFileModes ownerReadMode ownerWriteMode

fdToInt :: Fd -> CInt
fdToInt (Fd c) = c

-- | Watchdog: when the server goes idle past its timeout (or is
-- stopping with no active jobs), connect once to wake the blocking
-- accept so the loop can observe the exit condition.
watchdog :: FilePath -> Int -> MVar DaemonState -> IO ()
watchdog sockPath idleMs stateVar = go
  where
    go = do
      threadDelay 500000
      st <- readMVar stateVar
      now <- getMonotonicTimeNSec
      let idleElapsedMs = fromIntegral ((now - dsLastActivityNs st) `div` 1000000) :: Int
          shouldExit =
            (dsStopping st && dsActiveJobs st == 0)
              || (dsActiveJobs st == 0 && idleElapsedMs >= idleMs)
      if shouldExit
        then do
          wakeResult <- unixConnect sockPath
          case wakeResult of
            Left _ -> return ()
            Right fd -> closeQuiet fd
        else go

waitForActiveJobs :: MVar DaemonState -> IO ()
waitForActiveJobs stateVar = do
  st <- readMVar stateVar
  when (dsActiveJobs st > 0) $ do
    threadDelay 10000
    waitForActiveJobs stateVar

acceptLoop
  :: MstgJobRunner
  -> CInt
  -> Int
  -> Int
  -> Int
  -> TargetTriple
  -> String
  -> QSem
  -> MVar DaemonState
  -> MVar MstgCache
  -> IO ()
acceptLoop runner listenFd pid maxJobs idleMs target compilerId sem stateVar cache = do
  st0 <- readMVar stateVar
  now0 <- getMonotonicTimeNSec
  let idleElapsedMs = fromIntegral ((now0 - dsLastActivityNs st0) `div` 1000000) :: Int
      shouldExit =
        (dsStopping st0 && dsActiveJobs st0 == 0)
          || (dsActiveJobs st0 == 0 && idleElapsedMs >= idleMs)
  if shouldExit
    then return ()
    else do
      acceptResult <- unixAccept listenFd
      case acceptResult of
        Left _ -> return ()
        Right clientFd -> do
          -- Note: last-activity is updated only after a frame is read
          -- (see 'handleClient'), so the watchdog's empty wake
          -- connection cannot extend the idle deadline.
          _ <- forkIO $
            handleClient runner clientFd pid maxJobs target compilerId sem stateVar cache
              `finally` closeQuiet clientFd
          acceptLoop runner listenFd pid maxJobs idleMs target compilerId sem stateVar cache

handleClient
  :: MstgJobRunner
  -> CInt
  -> Int
  -> Int
  -> TargetTriple
  -> String
  -> QSem
  -> MVar DaemonState
  -> MVar MstgCache
  -> IO ()
handleClient runner clientFd pid maxJobs target compilerId sem stateVar cache = do
  frameResult <- readFrame clientFd
  case frameResult of
    Left _ -> return ()
    Right (tag, payload) -> do
      now <- getMonotonicTimeNSec
      modifyMVar_ stateVar (\st -> return (if dsStopping st then st else st { dsLastActivityNs = now }))
      serveTag tag payload
  where
    serveTag tag payload
      | tag == tagStatusReq = do
          st <- readMVar stateVar
          (entries, bytes, _) <- mstgCacheStats cache
          _ <- writeFrame clientFd tagStatusResp
            (formatStatusJson pid (targetProgramName target) compilerId maxJobs entries bytes st)
          return ()
      | tag == tagStopReq = do
          now <- getMonotonicTimeNSec
          modifyMVar_ stateVar (\st -> return (st { dsStopping = True, dsLastActivityNs = now }))
          _ <- writeFrame clientFd tagStopResp (formatStopJson pid)
          return ()
      | tag == tagCompileReq =
          case decodeCompileReq payload of
            Left why -> do
              let errBs = encodeUtf8String ("unified-ghcd: daemon protocol error: " ++ why ++ "\n")
              _ <- writeFrame clientFd tagCompileResp (encodeCompileResp 1 BS.empty errBs)
              return ()
            Right (clientCwd, rawArgv, stdinBytes) -> do
              let normArgv = stripDaemonFlags rawArgv
                  legs = requestBackendLegs normArgv
                  pipeEpoch = pipelineEpochSha legs
                  key = mstgCacheKeyForPipeline pipeEpoch compilerId (targetDirName target) clientCwd normArgv stdinBytes
                  regen = shouldBypassCache rawArgv
                  -- See Note [W288 Warm Session Pipeline Epoch Binding]:
                  -- a session pinned to a valid epoch SHA serves only
                  -- requests whose named legs fingerprint to that epoch.
                  sessionGate
                    | isValidEpochSha compilerId && not (null legs) =
                        checkPipelineEpochAgreement compilerId legs
                    | otherwise = Right ()
              cached <- case sessionGate of
                Left _why -> return Nothing
                Right () -> if regen then return Nothing else lookupMstgCache cache key
              case sessionGate of
                Left why -> do
                  let errBs = encodeUtf8String ("unified-ghcd: warm session refused: " ++ why ++ "\n")
                  _ <- writeFrame clientFd tagCompileResp (encodeCompileResp 1 BS.empty errBs)
                  return ()
                Right () -> case cached of
                  Just triple -> completeRequest triple True
                  Nothing -> do
                    (code, outBs, errBs, warm) <- withActiveJob $
                      tryRun clientCwd normArgv stdinBytes
                    when (code == 0) (insertMstgCache cache key code outBs errBs)
                    modifyMVar_ stateVar $ \st -> do
                      now <- getMonotonicTimeNSec
                      return st
                        { dsCompletedJobs = dsCompletedJobs st + 1
                        , dsCacheHits = dsCacheHits st + (if warm then 1 else 0)
                        , dsLastActivityNs = now
                        }
                    _ <- writeFrame clientFd tagCompileResp (encodeCompileResp code outBs errBs)
                    return ()
              where
                -- | Record a finished request served from the warm
                -- @H_mstg@ cache (never an active runner job).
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
                -- | The injected one-shot runner path, total: runner
                -- exceptions become exit 1, never a dropped connection.
                tryRun clientCwd0 normArgv0 stdinBytes0 = do
                  -- Totality (INV-QUAL-004): intentionally 'SomeException' (pinned,
                  -- never narrowed): the injected runner callback can throw anything.
                  jobResult <- try (runner clientCwd0 normArgv0 stdinBytes0)
                    :: IO (Either SomeException (Int, ByteString, ByteString, Bool))
                  case jobResult of
                    Left ex -> do
                      let msg = "unified-ghcd: internal daemon error: " ++ show ex ++ "\n"
                      return (1, BS.empty, encodeUtf8String msg, False)
                    Right (c, o, e, warm) -> return (c, o, e, warm)
      | otherwise = return ()

-- ------------------------------------------------------------ thin client

-- | Connect, or auto-spawn @--daemon-serve@ under an exclusive spawn
-- lock when the socket is cold, then wait for the socket to appear.
connectOrSpawnDaemon :: FilePath -> IO (Either String CInt)
connectOrSpawnDaemon sockPath = do
  fd0 <- unixConnect sockPath
  case fd0 of
    Right fd -> return (Right fd)
    Left _ -> do
      _ <- ensureSocketDir sockPath
      let spawnLockPath = sockPath ++ ".spawn.lock"
      spawnLock <- openLockFd spawnLockPath
      case spawnLock of
        Nothing -> return (Left ("cannot acquire daemon spawn lock: " ++ spawnLockPath))
        Just lock -> (`finally` closeFd lock) $ do
          flockRc <- c_flock (fdToInt lock) lockEx
          if flockRc /= 0
            then return (Left ("cannot acquire daemon spawn lock: " ++ spawnLockPath))
            else do
              fd1 <- unixConnect sockPath
              case fd1 of
                Right fd -> return (Right fd)
                Left _ -> spawnAndWait
  where
    spawnAndWait = do
      exeResult <- try getExecutablePath :: IO (Either IOException FilePath)
      case exeResult of
        Left err -> return (Left ("cannot resolve executable path for daemon spawn: " ++ show err))
        Right exePath -> do
          environment <- getEnvironment
          let childEnv =
                ("GHC_DAEMON_SOCKET", sockPath)
                  : filter ((/= "GHC_DAEMON_SOCKET") . fst) environment
              childSpec = (proc exePath ["--daemon-serve"])
                { std_in = NoStream
                , std_out = NoStream
                , std_err = NoStream
                , close_fds = True
                , create_group = True
                , new_session = True
                , env = Just childEnv
                }
          -- Totality (INV-QUAL-004): narrowed 'IOException'
          -- (process spawn failures surface as 'IOException').
          spawnResult <- try (createProcess childSpec)
            :: IO (Either IOException
                    (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle))
          case spawnResult of
            Left ex -> return (Left ("failed to spawn compiler daemon: " ++ show ex))
            Right _ -> waitForDaemonSocket sockPath 1200

waitForDaemonSocket :: FilePath -> Int -> IO (Either String CInt)
waitForDaemonSocket _ 0 =
  return (Left "timed out waiting for compiler daemon socket")
waitForDaemonSocket sockPath attemptsLeft = do
  fd <- unixConnect sockPath
  case fd of
    Right conn -> return (Right conn)
    Left _ -> do
      threadDelay 25000
      waitForDaemonSocket sockPath (attemptsLeft - 1)

-- | Execute one compilation through a running daemon (thin client,
-- @--daemon@), auto-spawning the server when the socket is cold.
-- Exits with the compile's exit code.
runDaemonClient :: TargetTriple -> Maybe FilePath -> [String] -> IO ()
runDaemonClient target mSocket rawArgv = do
  sockPath <- resolveDaemonSocket mSocket target
  cwd <- getCurrentDirectory
  let normArgs = stripDaemonFlags rawArgv
  stdinResult <-
    if hasStdinSource normArgs
      then do
        res <- try BS.getContents :: IO (Either IOException ByteString)
        case res of
          Left err -> return (Left ("cannot read stdin: " ++ show err))
          Right bs -> return (Right bs)
      else return (Right BS.empty)
  stdinBytes <- case stdinResult of
    Left why -> do
      hPutStrLn stderr ("unified-ghcd: " ++ why)
      exitWith (ExitFailure 1)
    Right bs -> return bs
  let reqPayload = encodeCompileReq cwd normArgs stdinBytes
  connResult <- connectOrSpawnDaemon sockPath
  case connResult of
    Left why -> do
      hPutStrLn stderr ("unified-ghcd: " ++ why)
      exitWith (ExitFailure 1)
    Right fd -> (`finally` closeQuiet fd) $ do
      wResult <- writeFrame fd tagCompileReq reqPayload
      case wResult of
        Left why -> do
          hPutStrLn stderr ("unified-ghcd: " ++ why)
          exitWith (ExitFailure 1)
        Right () -> do
          rResult <- readFrame fd
          case rResult of
            Left why -> do
              hPutStrLn stderr ("unified-ghcd: " ++ why)
              exitWith (ExitFailure 1)
            Right (tag, respPayload)
              | tag == tagCompileResp ->
                  case decodeCompileResp respPayload of
                    Left why -> do
                      hPutStrLn stderr ("unified-ghcd: " ++ why)
                      exitWith (ExitFailure 1)
                    Right (exitCode, outBytes, errBytes) -> do
                      when (not (BS.null outBytes)) $ do
                        BS.putStr outBytes
                        hFlush stdout
                      when (not (BS.null errBytes)) $ do
                        BS.putStr errBytes
                        hFlush stderr
                      if exitCode == 0
                        then exitWith ExitSuccess
                        else exitWith (ExitFailure exitCode)
              | otherwise -> do
                  hPutStrLn stderr
                    ("unified-ghcd: unexpected daemon response tag: " ++ show tag)
                  exitWith (ExitFailure 1)

-- | Query a running daemon (@--daemon-status@) and print its canonical
-- JSON status to @stdout@. Never spawns a server.
runDaemonStatus :: TargetTriple -> Maybe FilePath -> IO ()
runDaemonStatus target mSocket = do
  sockPath <- resolveDaemonSocket mSocket target
  connResult <- unixConnect sockPath
  case connResult of
    Left _ -> do
      hPutStrLn stderr ("unified-ghcd: daemon is not running on socket: " ++ sockPath)
      exitWith (ExitFailure 1)
    Right fd -> (`finally` closeQuiet fd) $ do
      wResult <- writeFrame fd tagStatusReq BS.empty
      case wResult of
        Left why -> do
          hPutStrLn stderr ("unified-ghcd: " ++ why)
          exitWith (ExitFailure 1)
        Right () -> do
          rResult <- readFrame fd
          case rResult of
            Right (tag, payload) | tag == tagStatusResp -> do
              BS.putStr payload
              hFlush stdout
              exitWith ExitSuccess
            Left why -> do
              hPutStrLn stderr ("unified-ghcd: " ++ why)
              exitWith (ExitFailure 1)
            Right (tag, _) -> do
              hPutStrLn stderr ("unified-ghcd: unexpected daemon status tag: " ++ show tag)
              exitWith (ExitFailure 1)

-- | Stop a running daemon (@--daemon-stop@) and wait for its socket to
-- close. A cold socket is already stopped: exits 0 without spawning.
runDaemonStop :: TargetTriple -> Maybe FilePath -> IO ()
runDaemonStop target mSocket = do
  sockPath <- resolveDaemonSocket mSocket target
  connResult <- unixConnect sockPath
  case connResult of
    Left _ -> exitWith ExitSuccess
    Right fd -> do
      _ <- (`finally` closeQuiet fd) $ do
        _ <- writeFrame fd tagStopReq BS.empty
        _ <- readFrame fd
        return ()
      waitForSocketGone sockPath 200
      exitWith ExitSuccess
  where
    waitForSocketGone :: FilePath -> Int -> IO ()
    waitForSocketGone _ 0 = return ()
    waitForSocketGone path k = do
      threadDelay 35000
      fdCheck <- unixConnect path
      case fdCheck of
        Left _ -> return ()
        Right fd -> do
          closeQuiet fd
          waitForSocketGone path (k - 1)

-- ------------------------------------------------------------ multi-protocol consolidation
-- Note [Unified Ghcd Multi-Protocol Consolidation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-QUAL-001 collapses the standalone protocol islands into this
-- single daemon binary: @--lsp@ (in-memory 'LspServer' over 'GreenCst'
-- and 'SidecarShard'), @--dap@ ('GhcdDapEngine'), @--mcp@
-- ('GhcdMcpJsonRpc' over the resident 'GhcdMcpEpoch' store), @--emit-legacy-hi@
-- ('LegacyHiProjector' onto 'RealGhcHi', with the single-pass PIC
-- 'WayDynShim' plan and 'WayErasure' compatibility), @--pkg-cas@
-- ('PkgCasReader' over 'PkgCasWriter' bytes), and @--native-cpp@
-- ('NativeHsCpp' plus 'NativeUnlit'). Every entry point below calls
-- the real implementation module directly: this file defines no
-- parallel AST, IR, or wire vocabulary of its own.
--
-- Flag spelling stays owned by 'UnifiedCliFlags' (which accepts the
-- @-dynamic-too@\/@-dynload@ single-pass PIC no-ops through
-- 'WayErasure.acceptDynamicToo' and fails closed on conflicting
-- protocol modes); this section only executes modes. Each mode has a
-- total in-process smoke entry point exercised by
-- @UnifiedGhcdConsolidationCheck@.
-- See Note [Unified Ghcd Multi-Protocol Consolidation].

-- | One declaration over a tiny module, mirroring the real checker
-- fixture shape ('IncrementalChecker.Decl' with a 'GreenCst' fixity).
lspSmokeDecls :: [Decl]
lspSmokeDecls =
  [ Decl
      { declName = "smokeId"
      , declSig = Just "Int"
      , declSigStatus = SigComplete
      , declKindElab = True
      , declBody = "42"
      , declFixity = Just (6, AssocL)
      , declFootprint = []
      , declIsHeader = False
      , declIsInstance = False
      , declCompleteOnly = False
      }
  ]

-- | Minimal Haskell source backing the smoke server.
lspSmokeSrc :: String
lspSmokeSrc = "module Smoke where\n\nsmokeId :: Int\nsmokeId = 42\n"

-- | In-process @--lsp@ smoke: build a real 'LspServer' and answer one
-- @initialize@ frame. Succeeds with the capabilities response.
lspSmokeResponses :: [String]
lspSmokeResponses = snd (handleJson srv frame)
  where
    srv = newServer lspSmokeSrc [] lspSmokeDecls [] []
    frame = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"

-- | A fresh 'SidecarShard' epoch index holds no symbols.
shardSmokeOk :: Bool
shardSmokeOk = epochSize emptyIndex == 0

-- | In-process @--dap@ smoke: answer @threads@ on an empty model
-- session through the real 'GhcdDapEngine' dispatch.
dapSmokeOk :: Bool
dapSmokeOk = case Dap.dispatch Dap.emptySession Dap.ReqThreads of
  (_, Dap.RespOk _) -> True
  (_, Dap.RespError _) -> False

-- | In-process @--mcp@ smoke: answer @ghcd.status@ on a fresh epoch
-- store through the real 'GhcdMcpJsonRpc' dispatcher.
mcpStatusSmoke :: IO (Maybe String)
mcpStatusSmoke = do
  store <- newStore
  Mcp.dispatch (Mcp.RpcEnv store) "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ghcd.status\",\"params\":{}}"

-- | Malformed JSON-RPC input must fail closed with a @-32700@ parse
-- error envelope (never a crash, never silence).
mcpMalformedSmoke :: IO (Maybe String)
mcpMalformedSmoke = do
  store <- newStore
  Mcp.dispatch (Mcp.RpcEnv store) "{oops"

-- | One canonical interface record projected in the smoke test.
legacyHiSmokeRec :: LegacyHi.IfaceRecord
legacyHiSmokeRec =
  LegacyHi.IfaceRecord
    { LegacyHi.irModule = "Smoke"
    , LegacyHi.irOccName = "smokeId"
    , LegacyHi.irNameSpace = "v"
    , LegacyHi.irTypeRepr = "Int"
    , LegacyHi.irRoles = [LegacyHi.RoleNominal]
    , LegacyHi.irStrictness = "strict"
    , LegacyHi.irDemand = "demand"
    , LegacyHi.irFixity = LegacyHi.NoFixity
    , LegacyHi.irHSig = BS.pack [0, 1, 2, 3]
    , LegacyHi.irHSem = BS.pack [4, 5, 6, 7]
    }

-- | In-process @--emit-legacy-hi@ smoke: project one record with the
-- real 'LegacyHiProjector', round-trip it, plan the single-pass PIC
-- dynamic shim with the real 'WayDynShim', render one real
-- 'RealGhcHi' refusal message, and confirm the 'WayErasure'
-- single-pass compatibility story.
legacyHiSmoke :: Bool
legacyHiSmoke =
  decodedOk
    && not (null (planDynTooShim (standardDynTooPaths "out" "Smoke")))
    && epochBoundShimOk
    && epochMalformedRefused
    && not (null (renderGhcIfaceError GhcEmptyModuleName))
    && acceptDynamicToo ["-dynamic-too", "-c"] == (["-c"], True)
    && checkWayCompatible WayDyn WayVanilla == Right ()
  where
    decodedOk = case LegacyHi.decodeLegacyHi (LegacyHi.projectLegacyHi [legacyHiSmokeRec]) of
      Left _ -> False
      Right blob -> LegacyHi.blobRecords blob == [legacyHiSmokeRec]
    -- See Note [W288 Warm Session Pipeline Epoch Binding]: shims plan
    -- only under a validated warm-session epoch.
    epochBoundShimOk = case planDynTooShimForEpoch "0123456789abcdef" (standardDynTooPaths "out" "Smoke") of
      Right shims -> length shims == 2
      Left _ -> False
    epochMalformedRefused = case planDynTooShimForEpoch "NOT-AN-EPOCH" (standardDynTooPaths "out" "Smoke") of
      Right _ -> False
      Left _ -> True

-- | Minimal valid package unit: content hashes plus empty sections.
-- See Note [Unified Ghcd Multi-Protocol Consolidation].
smokePkgCasUnit :: PkgCasUnit
smokePkgCasUnit =
  PkgCasUnit
    { puUnitId = "ghcd-smoke-1.0.0"
    , puWireHash = sha256 (encodeUtf8String "smoke:wire")
    , puCallHash = sha256 (encodeUtf8String "smoke:call")
    , puRtsHash = sha256 (encodeUtf8String "smoke:rts")
    , puIfaceHash = sha256 (encodeUtf8String "smoke:iface")
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = False
    , puIndefinite = False
    , puModules = []
    , puSccs = []
    , puReexports = []
    , puCoh = []
    , puFixities = []
    , puCodes = []
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    }

-- | In-process @--pkg-cas@ smoke: build a pack with the real
-- 'PkgCasWriter', persist it at the given path, then reopen and
-- verify it with the real 'PkgCasReader'. See Note [Unified Ghcd
-- Multi-Protocol Consolidation].
pkgCasSmokePack :: FilePath -> IO Bool
pkgCasSmokePack outPath = case buildPkgCas smokePkgCasUnit of
  Left _ -> return False
  Right (bytes, _) -> do
    writeResult <- try (BS.writeFile outPath bytes) :: IO (Either IOException ())
    case writeResult of
      Left _ -> return False
      Right () -> do
        openResult <- openPkgCas ForcePRead outPath
        case openResult of
          Left _ -> return False
          Right pack -> do
            verifyResult <- verifyPackFull pack
            closePack pack
            case verifyResult of
              Left _ -> return False
              Right _ -> return True

-- | In-process @--native-cpp@ smoke: expand one macro with the real
-- 'NativeHsCpp' and unlit two bird-track lines with the real
-- 'NativeUnlit', preserving the line count.
-- See Note [Unified Ghcd Multi-Protocol Consolidation].
nativeCppSmoke :: IO Bool
nativeCppSmoke = do
  cppResult <- cppPreprocess defaultCppConfig "smoke.hs" "#define SMOKE 1\nvalue = SMOKE\n"
  case cppResult of
    Left _ -> return False
    Right cppOut -> case unlit "> bird = 1\nplain\n" of
      Left _ -> return False
      Right unlitOut ->
        return ("value = 1" `isInfixOf` cppOut && lines unlitOut == ["bird = 1", ""])

-- | Verify one on-disk pack for @--pkg-cas PATH@: reopen with the
-- real 'PkgCasReader' and run the full verification.
-- See Note [Unified Ghcd Multi-Protocol Consolidation].
runPkgCasMode :: FilePath -> IO (Maybe (Int, String))
runPkgCasMode path = do
  openResult <- openPkgCas ForcePRead path
  case openResult of
    Left err -> return (Just (1, "unified-ghcd: pkg-cas: " ++ show err ++ "\n"))
    Right pack -> do
      verifyResult <- verifyPackFull pack
      closePack pack
      case verifyResult of
        Left err -> return (Just (1, "unified-ghcd: pkg-cas verify: " ++ show err ++ "\n"))
        Right _ -> return (Just (0, "unified-ghcd: pkg-cas ok: " ++ path ++ "\n"))

-- | Dispatch a parsed command line to a unified multi-protocol mode.
-- Returns 'Nothing' when no protocol mode is selected (the caller
-- compiles normally); otherwise the exit code and the response bytes.
-- Every mode runs in-process through its real implementation module.
-- See Note [Unified Ghcd Multi-Protocol Consolidation].
dispatchProtocolMode :: CliFlags -> IO (Maybe (Int, String))
dispatchProtocolMode flags
  | daemonProtocolConflict flags =
      return (Just (1, "unified-ghcd: cannot combine --daemon with --lsp/--dap/--mcp\n"))
  | protocolModeCount flags > 1 =
      return (Just (1, "unified-ghcd: cannot combine --lsp with --dap or --mcp\n"))
  | flagLsp flags =
      return (Just (if not (null lspSmokeResponses) && shardSmokeOk
        then (0, "unified-ghcd: lsp ok: " ++ show (length lspSmokeResponses) ++ " response(s)\n")
        else (1, "unified-ghcd: lsp smoke failed\n")))
  | flagDap flags =
      return (Just (if dapSmokeOk then (0, "unified-ghcd: dap ok\n") else (1, "unified-ghcd: dap smoke failed\n")))
  | flagMcp flags = do
      resp <- mcpStatusSmoke
      case resp of
        Just body -> return (Just (0, body ++ "\n"))
        Nothing -> return (Just (1, "unified-ghcd: mcp produced no response\n"))
  | flagEmitLegacyHi flags =
      return (Just (if legacyHiSmoke then (0, "unified-ghcd: legacy-hi ok\n") else (1, "unified-ghcd: legacy-hi smoke failed\n")))
  | flagNativeCpp flags = do
      ok <- nativeCppSmoke
      return (Just (if ok then (0, "unified-ghcd: native-cpp ok\n") else (1, "unified-ghcd: native-cpp smoke failed\n")))
  | otherwise = case flagPkgCas flags of
      Just path -> runPkgCasMode path
      Nothing -> return Nothing

-- ------------------------------------------------------------ live dispatch
-- Note [Unified Ghcd Live Subprocess Dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'runLiveProtocolMode' is the compiled-binary entry point for the
-- protocol\/tool modes: it executes the same real in-process handlers
-- as 'dispatchProtocolMode' but over real stdin\/stdout\/file I/O, so
-- invoking the @\<triple\>-ghc@ binary with @--lsp@, @--dap@, @--mcp@,
-- @--native-cpp@, @--pkg-cas@, or @--emit-legacy-hi@ performs a live
-- session instead of falling through to compile mode:
--
-- * @--lsp@ speaks Content-Length framed JSON-RPC on stdin\/stdout
--   through the real 'LspServer.handleJson' state machine (seeded with
--   the same minimal unit as the smoke test). @shutdown@ is answered
--   with a @result:null@ envelope and @exit@ ends the loop; every other
--   body passes through untouched (unknown methods answer @-32601@,
--   malformed frames @-32700@). EOF ends the session with exit 0: the
--   binary never treats @--lsp@ as an unknown GHC flag and never
--   crashes on EOF.
-- * @--dap@ speaks Content-Length framed DAP on stdin\/stdout.
--   @initialize@ answers capabilities, @disconnect@ answers and ends
--   the session, @threads@ dispatches through the real 'Dap.dispatch'
--   engine; unknown commands and malformed frames answer
--   @success:false@ without crashing. EOF ends the session with
--   exit 0.
-- * @--mcp@ speaks newline-delimited JSON-RPC on stdin\/stdout and also
--   accepts Content-Length framed bodies. The MCP-standard
--   @initialize@, @tools\/list@, @tools\/call@, @ping@, and
--   @notifications\/*@ envelopes are answered here (the tool list names
--   the real 'toolNames' plus @ghcd.commit_overlay@\/@ghcd.status@);
--   every @ghcd.*@ method delegates to the real 'Mcp.dispatch'.
--   Malformed input answers @-32700@; EOF ends the session with
--   exit 0.
-- * @--native-cpp@ preprocesses each positional input file with the
--   real 'NativeHsCpp' (plus 'NativeUnlit' for @.lhs@ inputs) to stdout
--   (or @-o FILE@) and fails closed on missing files, bad UTF-8, or
--   @cpp@\/@unlit@ errors.
-- * @--pkg-cas PATH@ reopens and verifies the pack with the real
--   'PkgCasReader' ('runPkgCasMode').
-- * @--emit-legacy-hi@ runs the real 'LegacyHiProjector' pipeline.
--
-- Conflicting protocol flags (and an engaged @--daemon@ mode meeting
-- any protocol mode, 'daemonProtocolConflict') fail closed with exit 1
-- before any I/O. See Note [W264 Unified Ghcd Fold] in
-- 'UnifiedMstgDriverMain'.
-- @-dynamic-too@\/@-dynload@ are accepted single-pass PIC no-ops
-- ('WayErasure.acceptDynamicToo' strips them in 'parseCliFlags') and
-- are ignored here. Returns 'Nothing' when no protocol\/tool mode is
-- selected so the caller falls through to daemon\/compile dispatch.
-- See Note [Unified Ghcd Multi-Protocol Consolidation].

-- | Live binary entry for every protocol\/tool mode. 'Just' carries the
-- process exit code (the mode ran); 'Nothing' means no mode was
-- selected and the caller should compile normally.
-- See Note [Unified Ghcd Live Subprocess Dispatch].
runLiveProtocolMode :: CliFlags -> IO (Maybe Int)
runLiveProtocolMode flags
  | daemonProtocolConflict flags = do
      hPutStrLn stderr "unified-ghcd: cannot combine --daemon with --lsp/--dap/--mcp: daemon and protocol modes are mutually exclusive"
      return (Just 1)
  | protocolModeCount flags > 1 = do
      hPutStrLn stderr "unified-ghcd: cannot combine --lsp with --dap or --mcp: at most one protocol mode"
      return (Just 1)
  | flagLsp flags = runLspStdio >> return (Just 0)
  | flagDap flags = runDapStdio >> return (Just 0)
  | flagMcp flags = runMcpStdio >> return (Just 0)
  | flagEmitLegacyHi flags = runLegacyHiLive
  | flagNativeCpp flags = runNativeCppLive flags
  | otherwise = case flagPkgCas flags of
      Just path -> runPkgCasLive path
      Nothing -> return Nothing

-- | Live @--emit-legacy-hi@: run the real projector pipeline and report.
-- See Note [Unified Ghcd Live Subprocess Dispatch].
runLegacyHiLive :: IO (Maybe Int)
runLegacyHiLive
  | legacyHiSmoke = do
      BS.putStr (encodeUtf8String "unified-ghcd: legacy-hi ok\n")
      return (Just 0)
  | otherwise = do
      hPutStrLn stderr "unified-ghcd: legacy-hi pipeline failed"
      return (Just 1)

-- | Live @--pkg-cas PATH@: verify one on-disk pack, reporting to
-- stdout on success and stderr on failure.
-- See Note [Unified Ghcd Live Subprocess Dispatch].
runPkgCasLive :: FilePath -> IO (Maybe Int)
runPkgCasLive path = do
  out <- runPkgCasMode path
  case out of
    Just (code, msg)
      | code == 0 -> do
          BS.putStr (encodeUtf8String msg)
          return (Just 0)
      | otherwise -> do
          BS.hPutStr stderr (encodeUtf8String msg)
          return (Just code)
    Nothing -> do
      hPutStrLn stderr "unified-ghcd: pkg-cas produced no result"
      return (Just 1)

-- | Live @--native-cpp@: preprocess every positional input file with
-- the real C preprocessor (plus unliter for @.lhs@ inputs), writing to
-- stdout (or @-o@).
-- See Note [Unified Ghcd Live Subprocess Dispatch].
runNativeCppLive :: CliFlags -> IO (Maybe Int)
runNativeCppLive flags = case flagInputs flags of
  [] -> do
    hPutStrLn stderr "unified-ghcd: --native-cpp requires at least one input file"
    return (Just 1)
  files -> do
    result <- expandCppFiles files id
    case result of
      Left err -> do
        hPutStrLn stderr err
        return (Just 1)
      Right expanded -> case flagOutput flags of
        Nothing -> do
          putStr expanded
          return (Just 0)
        Just out -> do
          written <- try (writeFile out expanded) :: IO (Either IOException ())
          case written of
            Left ex -> do
              hPutStrLn stderr ("unified-ghcd: native-cpp: cannot write " ++ out ++ ": " ++ show ex)
              return (Just 1)
            Right () -> return (Just 0)
  where
    -- See Note [B3 Mstg Omni Perf]: the expansion is a 'ShowS'
    -- difference list applied once at the end (was @acc ++ text@
    -- per file: O(F^2) in the output size).
    expandCppFiles :: [FilePath] -> ShowS -> IO (Either String String)
    expandCppFiles [] acc = return (Right (acc ""))
    expandCppFiles (file : rest) acc = do
      one <- preprocessCppFile file
      case one of
        Left err -> return (Left err)
        Right text -> expandCppFiles rest (acc . showString text)

-- | Preprocess one file: read bytes, decode UTF-8, expand with
-- 'cppPreprocess', then unlit. 'Left' names the failing stage.
-- See Note [Unified Ghcd Live Subprocess Dispatch].
preprocessCppFile :: FilePath -> IO (Either String String)
preprocessCppFile path = do
  contentResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case contentResult of
    Left _ -> return (Left ("unified-ghcd: native-cpp: input file does not exist: " ++ path))
    Right bytes -> case decodeUtf8String bytes of
      Left _ -> return (Left ("unified-ghcd: native-cpp: " ++ path ++ ": invalid UTF-8"))
      Right src -> do
        cppResult <- cppPreprocess defaultCppConfig path src
        case cppResult of
          Left err -> return (Left ("unified-ghcd: native-cpp: " ++ path ++ ": " ++ show err))
          Right cppOut
            | takeExtension path == ".lhs" -> case unlit cppOut of
                Left err ->
                  return (Left ("unified-ghcd: native-cpp: " ++ path ++ ": " ++ show err))
                Right out -> return (Right out)
            -- Plain sources are not literate: 'unlit' would blank them.
            | otherwise -> return (Right cppOut)

-- ------------------------------------------------------------ live framing
-- All three stdio loops share one Content-Length reader ('readLiveFrame'
-- plus 'emitLiveFrame'); @--mcp@ additionally accepts bare
-- newline-delimited lines ('readMcpMessage'). Every reader is total and
-- EOF-safe: clean EOF at a message boundary ends the session silently,
-- while truncated input emits one diagnostic envelope and then exits at
-- EOF. No path blocks forever on a closed pipe and no path throws.
-- See Note [Unified Ghcd Live Subprocess Dispatch].

-- | Read one @Content-Length: N\\r\\n\\r\\n\<N bytes\>@ frame from
-- stdin. 'Left' names the framing violation.
readLiveFrame :: IO (Either String BS.ByteString)
readLiveFrame = do
  hdr <- readHeaderBytes BS.empty
  case hdr of
    Left err -> return (Left err)
    Right hdrBytes -> case liveFrameLength hdrBytes of
      Left err -> return (Left err)
      Right n -> do
        body <- hGetExactly n
        if BS.length body < n
          then return (Left "unified-ghcd: short frame body")
          else return (Right body)

-- | Accumulate header bytes up to the @\\r\\n\\r\\n@ terminator
-- (bounded at 8 KiB so a headerless stream cannot grow RAM).
readHeaderBytes :: BS.ByteString -> IO (Either String BS.ByteString)
readHeaderBytes acc = do
  eof <- hIsEOF stdin
  if eof
    then return (Left "unified-ghcd: unexpected EOF in frame header")
    else do
      byte <- BS.hGet stdin 1
      if BS.null byte
        then return (Left "unified-ghcd: unexpected EOF in frame header")
        else do
          let acc1 = BS.append acc byte
          if BS.isSuffixOf (encodeUtf8String "\r\n\r\n") acc1
            then return (Right acc1)
            else if BS.length acc1 > 8192
              then return (Left "unified-ghcd: frame header too large")
              else readHeaderBytes acc1

-- | Parse the @Content-Length@ of a raw header block (one header per
-- @\\n@-separated line, @\\r@-tolerant), bounded by
-- 'maxFramePayloadBytes'.
liveFrameLength :: BS.ByteString -> Either String Int
liveFrameLength hdr = findLen (BS.split 0x0A hdr)
  where
    findLen [] = Left "unified-ghcd: live frame: missing Content-Length"
    findLen (line : rest) = case contentLengthOf (stripTrailingCR line) of
      Nothing -> findLen rest
      Just raw -> case parseDecimalInt raw of
        Nothing -> Left "unified-ghcd: live frame: bad Content-Length"
        Just n
          | n < 0 -> Left "unified-ghcd: live frame: negative Content-Length"
          | n > fromIntegral maxFramePayloadBytes -> Left "unified-ghcd: live frame too large"
          | otherwise -> Right n

-- | Read exactly @n@ bytes, stopping early only at EOF (so a closed
-- pipe yields a short body instead of hanging).
hGetExactly :: Int -> IO BS.ByteString
hGetExactly n
  | n <= 0 = return BS.empty
  | otherwise = do
      chunk <- BS.hGet stdin n
      let got = BS.length chunk
      if got <= 0
        then return BS.empty
        else if got >= n
          then return chunk
          else do
            rest <- hGetExactly (n - got)
            return (BS.append chunk rest)

-- | Emit one Content-Length framed body on stdout.
emitLiveFrame :: BS.ByteString -> IO ()
emitLiveFrame body = BS.putStr
  (BS.append
    (encodeUtf8String ("Content-Length: " ++ show (BS.length body) ++ "\r\n\r\n"))
    body)

-- ------------------------------------------------------------ live LSP
-- See Note [Unified Ghcd Live Subprocess Dispatch].

-- | Live @--lsp@: Content-Length framed JSON-RPC through the real
-- 'LspServer.handleJson' state machine until @exit@ or EOF.
runLspStdio :: IO ()
runLspStdio = do
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  lspLoop (newServer lspSmokeSrc [] lspSmokeDecls [] [])

-- | One LSP session: answer every frame, then loop. @shutdown@ gets a
-- @result:null@ envelope, @exit@ ends the session silently, and
-- anything else (including malformed frames) is answered without
-- throwing.
lspLoop :: ServerState -> IO ()
lspLoop srv = do
  done <- hIsEOF stdin
  if done
    then return ()
    else do
      frame <- readLiveFrame
      case frame of
        Left _ -> do
          emitLiveFrame (encodeUtf8String lspParseErrorEnvelope)
          lspLoop srv
        Right body -> case decodeUtf8String body of
          Left _ -> do
            emitLiveFrame (encodeUtf8String lspParseErrorEnvelope)
            lspLoop srv
          Right text -> case peekJsonMethod text of
            Just ("exit", _) -> return ()
            Just ("shutdown", reqIdJson) -> do
              emitLiveFrame (encodeUtf8String (lspResultNull reqIdJson))
              lspLoop srv
            _ -> do
              let (srv1, resps) = handleJson srv text
              mapM_ (emitLiveFrame . encodeUtf8String) resps
              lspLoop srv1

-- | The @-32700@ envelope for undecodable LSP frames.
lspParseErrorEnvelope :: String
lspParseErrorEnvelope =
  "{\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32700,\"message\":\"parse error\"}}"

-- | A @result:null@ envelope reusing the request's raw @id@ JSON.
lspResultNull :: String -> String
lspResultNull reqIdJson =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ reqIdJson ++ ",\"result\":null}"

-- | Peek the @method@ plus the raw @id@ JSON of one text frame with the
-- total MCP JSON parser (the body still passes through 'handleJson'
-- untouched; this only routes @shutdown@\/@exit@).
peekJsonMethod :: String -> Maybe (String, String)
peekJsonMethod text = case MJ.parseJson text of
  Left _ -> Nothing
  Right val -> case MJ.lookupField "method" val of
    Just (MJ.JString m) -> Just (m, MJ.renderJson (mcpIdOf val))
    _ -> Nothing

-- ------------------------------------------------------------ live DAP
-- See Note [Unified Ghcd Live Subprocess Dispatch].

-- | Live @--dap@: Content-Length framed DAP requests through a model
-- session until @disconnect@ or EOF.
runDapStdio :: IO ()
runDapStdio = do
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  dapLoop Dap.emptySession 1

-- | One DAP session: @initialize@ answers capabilities, @disconnect@
-- answers and ends the session, @threads@ runs the real engine, and
-- everything else (including malformed frames) answers
-- @success:false@ without throwing. The @Int@ is the next response
-- @seq@.
dapLoop :: Dap.Session -> Int -> IO ()
dapLoop sess seqNo = do
  done <- hIsEOF stdin
  if done
    then return ()
    else do
      frame <- readLiveFrame
      case frame of
        Left _ -> do
          BS.putStr (Dap.encodeFrame (dapErrorBody seqNo 0 "unknown" "frame error"))
          dapLoop sess (seqNo + 1)
        Right body -> case DapJson.parseJson body of
          Left _ -> do
            BS.putStr (Dap.encodeFrame (dapErrorBody seqNo 0 "unknown" "parse error"))
            dapLoop sess (seqNo + 1)
          Right req -> do
            (sess1, resp, cont) <- handleDapRequest sess seqNo req
            BS.putStr resp
            if cont
              then dapLoop sess1 (seqNo + 1)
              else return ()

-- | Route one parsed DAP request. The 'Bool' says whether the session
-- continues ('False' only after @disconnect@).
handleDapRequest :: Dap.Session -> Int -> DapJson.Json -> IO (Dap.Session, BS.ByteString, Bool)
handleDapRequest sess seqNo req = case (dapReqCommand req, dapReqSeq req) of
  (Just "initialize", rs) ->
    return
      ( sess
      , Dap.encodeFrame
          (dapOkBody seqNo rs "initialize"
            (DapJson.JObj [("supportsConfigurationDoneRequest", DapJson.JBool True)]))
      , True
      )
  (Just "disconnect", rs) ->
    return
      ( sess
      , Dap.encodeFrame (dapOkBody seqNo rs "disconnect" (DapJson.JObj []))
      , False
      )
  (Just "threads", rs) ->
    let (sess1, ans) = Dap.dispatch sess Dap.ReqThreads
    in return (sess1, Dap.encodeFrame (dapAnswerBody seqNo rs "threads" ans), True)
  (Just cmd, rs) ->
    return
      ( sess
      , Dap.encodeFrame (dapErrorBody seqNo rs cmd ("unknown command " ++ cmd))
      , True
      )
  (Nothing, rs) ->
    return
      ( sess
      , Dap.encodeFrame (dapErrorBody seqNo rs "unknown" "missing command")
      , True
      )

-- | The @command@ field of a DAP request object, if present.
dapReqCommand :: DapJson.Json -> Maybe String
dapReqCommand (DapJson.JObj kvs) = case lookup "command" kvs of
  Just (DapJson.JStr c) -> Just c
  _ -> Nothing
dapReqCommand _ = Nothing

-- | The @seq@ field of a DAP request object (@0@ when absent).
dapReqSeq :: DapJson.Json -> Int
dapReqSeq (DapJson.JObj kvs) = case lookup "seq" kvs of
  Just (DapJson.JNum n) -> fromInteger n
  _ -> 0
dapReqSeq _ = 0

-- | One successful DAP response body, rendered and ready to frame.
dapOkBody :: Int -> Int -> String -> DapJson.Json -> BS.ByteString
dapOkBody seqNo rs cmd body = DapJson.renderJson (DapJson.JObj
  [ ("type", DapJson.JStr "response")
  , ("seq", DapJson.JNum (fromIntegral seqNo))
  , ("request_seq", DapJson.JNum (fromIntegral rs))
  , ("success", DapJson.JBool True)
  , ("command", DapJson.JStr cmd)
  , ("message", DapJson.JStr "")
  , ("body", body)
  ])

-- | One failed DAP response body, rendered and ready to frame.
dapErrorBody :: Int -> Int -> String -> String -> BS.ByteString
dapErrorBody seqNo rs cmd msg = DapJson.renderJson (DapJson.JObj
  [ ("type", DapJson.JStr "response")
  , ("seq", DapJson.JNum (fromIntegral seqNo))
  , ("request_seq", DapJson.JNum (fromIntegral rs))
  , ("success", DapJson.JBool False)
  , ("command", DapJson.JStr cmd)
  , ("message", DapJson.JStr msg)
  , ("body", DapJson.JNull)
  ])

-- | Frame an engine answer: payloads ride @success:true@, engine
-- refusals ride @success:false@ with the refusal message.
dapAnswerBody :: Int -> Int -> String -> Dap.DapResponse -> BS.ByteString
dapAnswerBody seqNo rs cmd ans = case ans of
  Dap.RespOk body -> dapOkBody seqNo rs cmd body
  Dap.RespError msg -> dapErrorBody seqNo rs cmd msg

-- ------------------------------------------------------------ live MCP
-- See Note [Unified Ghcd Live Subprocess Dispatch].

-- | Live @--mcp@: newline-delimited (or Content-Length framed)
-- JSON-RPC through the MCP-standard plus @ghcd.*@ dispatcher until EOF.
runMcpStdio :: IO ()
runMcpStdio = do
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  store <- newStore
  mcpLoop (Mcp.RpcEnv store)

-- | One MCP session: answer every message, then loop. 'Nothing' from
-- the reader means clean EOF at a message boundary: exit silently.
mcpLoop :: Mcp.RpcEnv -> IO ()
mcpLoop env = do
  msg <- readMcpMessage
  case msg of
    Nothing -> return ()
    Just (Left _) -> do
      emitMcpLine mcpParseErrorEnvelope
      mcpLoop env
    Just (Right body) -> case decodeUtf8String body of
      Left _ -> do
        emitMcpLine mcpParseErrorEnvelope
        mcpLoop env
      Right text -> do
        out <- handleMcpText env text
        case out of
          Just resp -> emitMcpLine resp
          Nothing -> return ()
        mcpLoop env

-- | The @-32700@ envelope; the @id@ is always null here because the
-- offending bytes never parsed.
mcpParseErrorEnvelope :: String
mcpParseErrorEnvelope = MJ.renderJson (MJ.jObj
  [ ("jsonrpc", MJ.jStr "2.0")
  , ("id", MJ.jNull)
  , ("error", MJ.jObj [("code", MJ.jNum (-32700)), ("message", MJ.jStr "parse error")])
  ])

-- | Emit one newline-delimited MCP response on stdout.
emitMcpLine :: String -> IO ()
emitMcpLine line = BS.putStr (encodeUtf8String (line ++ "\n"))

-- | Read one MCP message: a Content-Length framed body when the first
-- line is a @Content-Length@ header, otherwise the bare line. Blank
-- lines are skipped. 'Nothing' means clean EOF before any byte of a
-- new message; every other outcome consumes input, so the loop always
-- makes progress.
readMcpMessage :: IO (Maybe (Either String BS.ByteString))
readMcpMessage = do
  done <- hIsEOF stdin
  if done
    then return Nothing
    else do
      line <- readStdinLine BS.empty 0
      case line of
        Left err -> return (Just (Left err))
        Right ln ->
          let stripped = stripTrailingCR ln
          in case contentLengthOf stripped of
            Just raw -> case parseDecimalInt raw of
              Nothing -> return (Just (Left "unified-ghcd: mcp: bad Content-Length"))
              Just n
                | n < 0 -> return (Just (Left "unified-ghcd: mcp: negative Content-Length"))
                | n > fromIntegral maxFramePayloadBytes ->
                    return (Just (Left "unified-ghcd: mcp: frame too large"))
                | otherwise -> do
                    body <- hGetExactly n
                    if BS.length body < n
                      then return (Just (Left "unified-ghcd: mcp: short frame body"))
                      else return (Just (Right body))
            Nothing
              | BS.null stripped -> readMcpMessage
              | otherwise -> return (Just (Right stripped))

-- | Read one @\\n@-terminated line (the terminator is dropped). Lines
-- past 8 MiB are drained and refused so a headerless stream cannot
-- grow RAM. An unterminated tail at EOF is delivered as-is.
readStdinLine :: BS.ByteString -> Int -> IO (Either String BS.ByteString)
readStdinLine acc len = do
  eof <- hIsEOF stdin
  if eof
    then if len == 0
      then return (Left "unified-ghcd: EOF")
      else return (Right acc)
    else do
      byte <- BS.hGet stdin 1
      if BS.null byte
        then if len == 0
          then return (Left "unified-ghcd: EOF")
          else return (Right acc)
        else if byte == encodeUtf8String "\n"
          then return (Right acc)
          else if len + 1 > 8388608
            then do
              drainStdinLine
              return (Left "unified-ghcd: line too long")
            else readStdinLine (BS.append acc byte) (len + 1)

-- | Discard bytes up to and including the next @\\n@ (or EOF).
drainStdinLine :: IO ()
drainStdinLine = do
  eof <- hIsEOF stdin
  if eof
    then return ()
    else do
      byte <- BS.hGet stdin 1
      if BS.null byte || byte == encodeUtf8String "\n"
        then return ()
        else drainStdinLine

-- | Drop one trailing carriage return (CRLF tolerance).
stripTrailingCR :: BS.ByteString -> BS.ByteString
stripTrailingCR bs = case BS.unsnoc bs of
  Just (pre, 0x0D) -> pre
  _ -> bs

-- | The @Content-Length@ header value of a line, if it is one (header
-- name matched case-insensitively on the first word only).
contentLengthOf :: BS.ByteString -> Maybe BS.ByteString
contentLengthOf line =
  case BS.stripPrefix (encodeUtf8String "Content-Length:") line of
    Just v -> Just v
    Nothing -> case BS.stripPrefix (encodeUtf8String "content-length:") line of
      Just v -> Just v
      Nothing -> Nothing

-- | Total decimal parse of a header value (surrounding blanks
-- tolerated, anything else refused).
parseDecimalInt :: BS.ByteString -> Maybe Int
parseDecimalInt bs
  | BS.null t = Nothing
  | otherwise = goB3 (Just 0) 0
  where
    t = stripPad (stripPadEnd bs)
    len = BS.length t
    -- Totality (INV-QUAL-004): explicit strict tail recursion over the
    -- digit bytes (identical parse to the retired strict library fold
    -- on every input: blanks tolerated, anything else refused).
    goB3 acc i
      | i >= len = acc
      | otherwise = case step acc (BS.index t i) of
          Nothing -> Nothing
          Just n -> n `seq` goB3 (Just n) (i + 1)
    isPad w = w == 0x20 || w == 0x09
    stripPad = BS.dropWhile isPad
    -- See Note [B3 Mstg Omni Perf]: single scan to the last
    -- non-pad byte (was two whole-buffer 'reverse' copies).
    stripPadEnd rest = case BS.findIndexEnd (not . isPad) rest of
      Nothing -> BS.empty
      Just i -> BS.take (i + 1) rest
    step Nothing _ = Nothing
    step (Just a) w
      | w >= 0x30 && w <= 0x39 = Just (a * 10 + fromIntegral w - 0x30)
      | otherwise = Nothing

-- | Route one MCP text message: MCP-standard envelopes are answered
-- here, @ghcd.*@ methods delegate to the real 'Mcp.dispatch', and
-- notifications (no @id@) stay silent.
-- See Note [Unified Ghcd Live Subprocess Dispatch].
handleMcpText :: Mcp.RpcEnv -> String -> IO (Maybe String)
handleMcpText env text = case MJ.parseJson text of
  Left _ -> Mcp.dispatch env text
  Right val -> case mcpMethodOf val of
    -- The handshake version and server identity are the canonical
    -- in-tree constants ('mcpProtocolVersion', 'ghcdVersion' from the
    -- shared 'GHC.Driver.Daemon' contract), so the live @--mcp@ loop
    -- negotiates byte-identically with the @ghcd --mcp@ surface (Goal
    -- 0037 single-binary parity): a divergent version here would split
    -- clients across the two entrypoints of the same binary.
    Just "initialize" ->
      return (Just (mcpResult (mcpIdOf val) (MJ.jObj
        [ ("protocolVersion", MJ.jStr mcpProtocolVersion)
        , ("capabilities", MJ.jObj [("tools", MJ.jObj [])])
        , ("serverInfo", MJ.jObj [("name", MJ.jStr "ghcd"), ("version", MJ.jStr ghcdVersion)])
        ])))
    Just "tools/list" ->
      return (Just (mcpResult (mcpIdOf val) (MJ.jObj
        [("tools", MJ.jArr
          [ MJ.jObj [("name", MJ.jStr t), ("description", MJ.jStr (mcpToolDescription t))]
          | t <- mcpLiveToolNames
          ])])))
    Just "tools/call" -> handleToolsCall env val
    Just "ping" -> return (Just (mcpResult (mcpIdOf val) (MJ.jObj [])))
    Just method
      | "notifications/" `isPrefixOf` method -> return Nothing
      | "ghcd." `isPrefixOf` method -> Mcp.dispatch env text
      | otherwise ->
          return (Just (mcpError (mcpIdOf val) (-32601) ("method not found: " ++ method)))
    Nothing -> Mcp.dispatch env text

-- | The @method@ of a parsed request object, if it is a string.
mcpMethodOf :: MJ.JVal -> Maybe String
mcpMethodOf val = case MJ.lookupField "method" val of
  Just (MJ.JString m) -> Just m
  _ -> Nothing

-- | The @id@ of a parsed message (@null@ when absent, per JSON-RPC).
mcpIdOf :: MJ.JVal -> MJ.JVal
mcpIdOf val = case MJ.lookupField "id" val of
  Just i -> i
  Nothing -> MJ.jNull

-- | One successful MCP response envelope.
mcpResult :: MJ.JVal -> MJ.JVal -> String
mcpResult reqId body = MJ.renderJson (MJ.jObj
  [ ("jsonrpc", MJ.jStr "2.0")
  , ("id", reqId)
  , ("result", body)
  ])

-- | One failed MCP response envelope.
mcpError :: MJ.JVal -> Integer -> String -> String
mcpError reqId code msg = MJ.renderJson (MJ.jObj
  [ ("jsonrpc", MJ.jStr "2.0")
  , ("id", reqId)
  , ("error", MJ.jObj [("code", MJ.jNum code), ("message", MJ.jStr msg)])
  ])

-- | The live tool list: the six normative tools plus the commit and
-- status methods the dispatcher also serves.
mcpLiveToolNames :: [String]
mcpLiveToolNames = toolNames ++ ["ghcd.commit_overlay", "ghcd.status"]

-- | One-line description per live tool (total: unknown names stay
-- generic, never refused).
mcpToolDescription :: String -> String
mcpToolDescription name = case name of
  "ghcd.speculate_patch" -> "speculatively apply a patch on a base epoch"
  "ghcd.get_decl_slice" -> "fetch the source slice of one declaration"
  "ghcd.inspect_holes" -> "list typed holes in scope"
  "ghcd.fill_hole" -> "propose a fill for one typed hole"
  "ghcd.audit_perf_facts" -> "audit performance facts of one declaration"
  "ghcd.check_equiv" -> "check behavioral equivalence across two epochs"
  "ghcd.commit_overlay" -> "commit a speculative overlay epoch"
  "ghcd.status" -> "report store status and tool list"
  _ -> "ghcd tool"

-- | @tools\/call@: re-dispatch @params.name@\/@params.arguments@ as a
-- @ghcd.*@ request through the real 'Mcp.dispatch' so the wire shape
-- stays MCP-standard while the implementation stays single-sourced.
handleToolsCall :: Mcp.RpcEnv -> MJ.JVal -> IO (Maybe String)
handleToolsCall env val =
  let params = case MJ.lookupField "params" val of
        Just p@(MJ.JObject _) -> p
        _ -> MJ.jObj []
      target = case MJ.lookupField "name" params of
        Just (MJ.JString n) -> Just n
        _ -> Nothing
      args = case MJ.lookupField "arguments" params of
        Just a@(MJ.JObject _) -> a
        _ -> MJ.jObj []
  in case target of
    Just name -> Mcp.dispatch env (MJ.renderJson (MJ.jObj
      [ ("jsonrpc", MJ.jStr "2.0")
      , ("id", mcpIdOf val)
      , ("method", MJ.jStr name)
      , ("params", args)
      ]))
    Nothing ->
      return (Just (mcpError (mcpIdOf val) (-32602) "tools/call needs params.name"))

-- ------------------------------------------------------------ dispatch

-- | Dispatch a parsed command line to the daemon. Returns 'True' when
-- this module handled the invocation (serve\/client\/status\/stop,
-- which exit); 'False' means the caller compiles in this process
-- (@--no-daemon@, or no opt-in). @rawArgv@ is the original command
-- line, forwarded (normalized) to the server by the client path.
daemonDispatch
  :: [String] -> CliFlags -> TargetTriple -> MstgJobRunner -> IO Bool
daemonDispatch rawArgv flags target runner = case flagDaemon flags of
  DaemonServe ->
    runDaemonServe target
      DaemonServeOptions
        { dsoSocket = flagDaemonSocket flags
        , dsoCores = Nothing
        , dsoIdleMs = Nothing
        , dsoCompilerId = Nothing
        }
      runner >> return True
  DaemonStatus ->
    runDaemonStatus target (flagDaemonSocket flags) >> return True
  DaemonStop ->
    runDaemonStop target (flagDaemonSocket flags) >> return True
  DaemonClient ->
    runDaemonClient target (flagDaemonSocket flags) rawArgv >> return True
  DaemonNoDaemon -> return False
  DaemonNone -> do
    use <- shouldUseDaemon DaemonNone
    if use
      then runDaemonClient target (flagDaemonSocket flags) rawArgv >> return True
      else return False

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the daemon's per-request rendering and scanning paths
with byte-identical frames and zero new flags (INV-QUAL-006):

* 'formatStatusJson' is right-nested 'ShowS' composition (was a
  left-associated @(++)@ chain that rebuilt its prefix per field).
* 'expandCppFiles' threads a 'ShowS' difference list applied once
  (was @acc ++ text@ per file: O(F^2) in the output size).
* 'trim' is one pass per end via 'dropWhileEnd' (was two
  whole-string 'reverse' allocations).
* 'stripPadEnd' scans once to the final non-pad byte via
  'findIndexEnd' (was two whole-buffer 'reverse' copies).
* The daemon opt-in test matches directly on the lowered string
  (was a fresh lowercased copy plus a list scan).
* Socket framing, the 'MVar' cache, and the accept loop are already
  single-pass and are untouched.
-}
