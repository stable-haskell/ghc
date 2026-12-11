-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Transports for @ghcd --mcp@: stdio plus TCP @127.0.0.1@ and Unix-domain
-- sockets via direct libc FFI (the pinned oracle set has no @network@
-- package, so sockets go through @"sys/socket.h"@ imports).
--
-- Security posture (PRD §7): TCP binds strictly to loopback
-- (@INADDR_LOOPBACK@ is the only address this module can express — the
-- bind path takes a port, never an address); UDS paths are unlinked
-- before bind and chmod'ed @0600@ by the server entry point.
--
-- Framing is newline-delimited JSON-RPC 2.0 on every transport (see
-- Note [JSON-RPC framing]): 'recvBoundedLine' hands the JSON layer
-- bytes 1:1 (@Word8@ to 'Char'), so invalid UTF-8 can never crash
-- this layer — it only shapes the characters the parser sees.
-- Frames are bounded at 'GhcdMcpEpoch.maxMcpFrameBytes' and buffered
-- per descriptor, so pipelined frames arriving in one read each
-- deliver in order instead of the tail being dropped (see Note
-- [W288-g09 bounded socket framing]).
module GhcdMcpTransport
  ( FdSock (..)
  , bindTcpLoopback
  , bindUds
  , acceptConn
  , connectTcp
  , connectUds
  , closeSock
  , sendLine
  , recvLine
  , recvBoundedLine
  , FrameState (..)
  , emptyFrameState
  , feedFrameChunk
  , finishFrameState
  , oversizedFrame
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import qualified Data.Map.Strict as Map
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Array (allocaArray, pokeArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peek)
import GhcdMcpEpoch (maxMcpFrameBytes)
import GhcdMcpTypes (stripFrameCr)
import System.IO.Unsafe (unsafePerformIO)

newtype FdSock = FdSock { unFd :: CInt }
  deriving (Eq, Show)

foreign import ccall unsafe "sys/socket.h socket"
  c_socket :: CInt -> CInt -> CInt -> IO CInt

foreign import ccall unsafe "sys/socket.h bind"
  c_bind :: CInt -> Ptr Word8 -> CUInt -> IO CInt

foreign import ccall unsafe "sys/socket.h listen"
  c_listen :: CInt -> CInt -> IO CInt

-- Blocking calls are 'safe' so the capability is released while another
-- Haskell thread waits: with the default single capability, 'unsafe'
-- here deadlocks a forkIO server against its own client.
foreign import ccall safe "sys/socket.h accept"
  c_accept :: CInt -> Ptr Word8 -> Ptr CUInt -> IO CInt

foreign import ccall safe "sys/socket.h connect"
  c_connect :: CInt -> Ptr Word8 -> CUInt -> IO CInt

foreign import ccall unsafe "sys/socket.h setsockopt"
  c_setsockopt :: CInt -> CInt -> CInt -> Ptr CInt -> CUInt -> IO CInt

foreign import ccall unsafe "unistd.h close"
  c_close :: CInt -> IO CInt

foreign import ccall safe "unistd.h read"
  c_read :: CInt -> Ptr Word8 -> CUInt -> IO CInt

foreign import ccall safe "unistd.h write"
  c_write :: CInt -> Ptr Word8 -> CUInt -> IO CInt

foreign import ccall unsafe "unistd.h unlink"
  c_unlink :: Ptr Word8 -> IO CInt

afInet, afUnix, sockStream :: CInt
afInet = 2
afUnix = 1
sockStream = 1

solSocket, soReuseAddr :: CInt
solSocket = 0xffff
soReuseAddr = 0x0004

unlinkPath :: FilePath -> IO ()
unlinkPath path = allocaArray (length path + 1) $ \p -> do
  pokeArray p (map (fromIntegral . fromEnum) path ++ [0])
  _ <- c_unlink p
  pure ()

-- | sockaddr_in (Darwin layout): len(1) family(1) port-BE(2) addr-BE(4) zero(8).
withSockaddrIn :: Int -> (Ptr Word8 -> IO a) -> IO a
withSockaddrIn port act = allocaArray 16 $ \p -> do
  pokeArray p
    [ 16, 2
    , fromIntegral (port `div` 256), fromIntegral (port `mod` 256)
    , 127, 0, 0, 1
    , 0, 0, 0, 0, 0, 0, 0, 0
    ]
  act p

-- | sockaddr_un (Darwin layout): len(1) family(1) path[104]. Passes the
-- bound length alongside the pointer.
withSockaddrUn :: FilePath -> (Ptr Word8 -> Int -> IO a) -> IO a
withSockaddrUn path act = allocaArray 106 $ \p -> do
  let bytes = map (fromIntegral . fromEnum) (take 103 path ++ "\0") :: [Word8]
      len = 2 + length bytes
  pokeArray p ([fromIntegral len, 1] ++ bytes ++ replicate (106 - 2 - length bytes) 0)
  act p len

-- | Bind TCP on 127.0.0.1:port (loopback only — no address parameter).
bindTcpLoopback :: Int -> IO (Either String FdSock)
bindTcpLoopback port = do
  fd <- c_socket afInet sockStream 0
  if fd < 0
    then pure (Left "socket() failed")
    else with (1 :: CInt) $ \one -> do
      _ <- c_setsockopt fd solSocket soReuseAddr one 4
      rc <- withSockaddrIn port $ \p -> c_bind fd p 16
      if rc /= 0
        then closeSock (FdSock fd) >> pure (Left ("bind 127.0.0.1:" ++ show port ++ " failed"))
        else do
          lr <- c_listen fd 16
          if lr /= 0
            then closeSock (FdSock fd) >> pure (Left "listen() failed")
            else pure (Right (FdSock fd))

-- | Bind a UDS listener, unlinking a stale path first. The server entry
-- point applies @0600@ via 'System.Posix.Files.setFileMode'.
bindUds :: FilePath -> IO (Either String FdSock)
bindUds path = do
  unlinkPath path
  fd <- c_socket afUnix sockStream 0
  if fd < 0
    then pure (Left "socket(AF_UNIX) failed")
    else do
      rc <- withSockaddrUn path $ \p len -> c_bind fd p (fromIntegral len)
      if rc /= 0
        then closeSock (FdSock fd) >> pure (Left ("bind " ++ path ++ " failed"))
        else do
          lr <- c_listen fd 16
          if lr /= 0
            then closeSock (FdSock fd) >> pure (Left "listen() failed")
            else pure (Right (FdSock fd))

acceptConn :: FdSock -> IO (Either String FdSock)
acceptConn (FdSock fd) = do
  c <- c_accept fd nullPtr nullPtr
  if c < 0 then pure (Left "accept() failed") else pure (Right (FdSock c))

connectTcp :: Int -> IO (Either String FdSock)
connectTcp port = do
  fd <- c_socket afInet sockStream 0
  if fd < 0
    then pure (Left "socket() failed")
    else do
      rc <- withSockaddrIn port $ \p -> c_connect fd p 16
      if rc /= 0
        then closeSock (FdSock fd) >> pure (Left ("connect 127.0.0.1:" ++ show port ++ " failed"))
        else pure (Right (FdSock fd))

connectUds :: FilePath -> IO (Either String FdSock)
connectUds path = do
  fd <- c_socket afUnix sockStream 0
  if fd < 0
    then pure (Left "socket(AF_UNIX) failed")
    else do
      rc <- withSockaddrUn path $ \p len -> c_connect fd p (fromIntegral len)
      if rc /= 0
        then closeSock (FdSock fd) >> pure (Left ("connect " ++ path ++ " failed"))
        else pure (Right (FdSock fd))

closeSock :: FdSock -> IO ()
closeSock (FdSock fd) = do
  -- Drop buffered framing state so a reused descriptor number can
  -- never inherit a previous connection's partial frame.
  _ <- modifyMVar frameStatesRef $ \m -> pure (Map.delete fd m, ())
  _ <- c_close fd
  pure ()

-- | Write one line (plus @\n@), handling short writes.
sendLine :: FdSock -> String -> IO Bool
sendLine (FdSock fd) line = allocaArray (length bytes + 1) $ \p -> do
  pokeArray p bytes
  go p (length bytes)
  where
    bytes = map (fromIntegral . fromEnum) (line ++ "\n") :: [Word8]
    go _ 0 = pure True
    go p n = do
      w <- c_write fd p (fromIntegral n)
      if w <= 0 then pure False else go (p `plusPtr` fromIntegral w) (n - fromIntegral w)

-- Note [W288-g09 bounded socket framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The stdio reader in "GhcdMcpMain" already caps a frame at
-- 'GhcdMcpEpoch.maxMcpFrameBytes'; the socket reader previously
-- accumulated without bound (a peer could force unbounded allocation
-- with a newline-free stream) and discarded every byte after the
-- first newline of a read chunk, silently dropping pipelined
-- requests. 'feedFrameChunk' is the pure core: buffered bytes are
-- kept (reversed, with a tracked length so the bound check is O(1)
-- per chunk), every complete frame in a chunk is delivered in order,
-- one trailing @\r@ is stripped, and a frame exceeding the bound
-- switches to a discarding state that drops bytes to the next
-- newline and then resynchronizes — the oversized frame fails
-- closed ('Left' 'oversizedFrame') and the following frame is
-- unaffected. 'recvBoundedLine' drives it over a descriptor with a
-- per-fd state register (cleared by 'closeSock' and at EOF, so a
-- reused fd never inherits a stale partial frame).
--
-- See Note [W288-g09 bounded socket framing] at 'feedFrameChunk',
-- 'finishFrameState' and 'recvBoundedLine'.

-- | The fail-closed marker for a frame over the byte bound. See Note
-- [W288-g09 bounded socket framing].
oversizedFrame :: String
oversizedFrame = "oversized frame"

-- | Pure framing state: reversed buffered bytes with a tracked
-- length, a discard flag for an over-bound frame, and complete
-- frames already fed but not yet consumed by the IO driver.
data FrameState = FrameState
  { fsBufRev :: !String
  , fsBufLen :: !Int
  , fsDiscarding :: !Bool
  , fsPending :: ![Either String String]
  } deriving (Eq, Show)

-- | A fresh framing state. See Note [W288-g09 bounded socket framing].
emptyFrameState :: FrameState
emptyFrameState = FrameState [] 0 False []

clearBuf :: FrameState -> FrameState
clearBuf st = st { fsBufRev = [], fsBufLen = 0 }

-- | Feed one read chunk, returning the updated state and every frame
-- the chunk completed, in order. An over-bound frame yields exactly
-- one @Left oversizedFrame@ and is dropped to its newline. See Note
-- [W288-g09 bounded socket framing].
feedFrameChunk :: Int -> FrameState -> String -> (FrameState, [Either String String])
feedFrameChunk maxBytes st0 chunk = go st0 chunk []
  where
    go st [] acc = (st, reverse acc)
    go st cs acc
      | fsDiscarding st = case break (== '\n') cs of
          (_dropped, '\n' : rest) ->
            go (clearBuf st { fsDiscarding = False }) rest (Left oversizedFrame : acc)
          (_dropped, _noNewline) ->
            (clearBuf st, reverse acc)
      | otherwise = case break (== '\n') cs of
          (seg, '\n' : rest)
            | fsBufLen st + length seg > maxBytes ->
                go (clearBuf st) rest (Left oversizedFrame : acc)
            | otherwise ->
                go (clearBuf st) rest
                  (Right (stripFrameCr (reverse (fsBufRev st) ++ seg)) : acc)
          (seg, _noNewline)
            | fsBufLen st + length seg > maxBytes ->
                (clearBuf st { fsDiscarding = True }, reverse acc)
            | otherwise ->
                go st { fsBufRev = reverse seg ++ fsBufRev st
                      , fsBufLen = fsBufLen st + length seg
                      } [] acc

-- | End-of-stream flush: pending frames, then the final
-- unterminated line if any byte was buffered (matching the stdio
-- reader), or one oversized refusal in discard state. See Note
-- [W288-g09 bounded socket framing].
finishFrameState :: FrameState -> (FrameState, [Either String String])
finishFrameState st = (emptyFrameState, fsPending st ++ final)
  where
    final
      | fsDiscarding st = [Left oversizedFrame]
      | fsBufLen st > 0 = [Right (stripFrameCr (reverse (fsBufRev st)))]
      | otherwise = []

{-# NOINLINE frameStatesRef #-}
frameStatesRef :: MVar (Map.Map CInt FrameState)
frameStatesRef = unsafePerformIO (newMVar Map.empty)

takeFrameState :: CInt -> IO FrameState
takeFrameState fd = modifyMVar frameStatesRef $ \m ->
  let st = Map.findWithDefault emptyFrameState fd m
  in pure (Map.insert fd st m, st)

putFrameState :: CInt -> FrameState -> IO ()
putFrameState fd st = modifyMVar frameStatesRef $ \m ->
  pure (Map.insert fd st m, ())

dropFrameState :: CInt -> IO ()
dropFrameState fd = modifyMVar frameStatesRef $ \m ->
  pure (Map.delete fd m, ())

-- | Read one bounded frame: @Just (Right line)@ without its newline
-- (one trailing @\r@ stripped), @Just (Left oversizedFrame)@ for a
-- frame over 'GhcdMcpEpoch.maxMcpFrameBytes' (already drained to its
-- newline, so the next call resynchronizes), 'Nothing' on EOF before
-- any byte. See Note [W288-g09 bounded socket framing].
recvBoundedLine :: FdSock -> IO (Maybe (Either String String))
recvBoundedLine (FdSock fd) = do
  st <- takeFrameState fd
  case fsPending st of
    (frame : rest) -> putFrameState fd st { fsPending = rest } >> pure (Just frame)
    [] -> readChunk st
  where
    readChunk st = allocaArray 8192 $ \buf -> do
      n <- c_read fd buf 8192
      if n <= 0
        then do
          dropFrameState fd
          pure (case snd (finishFrameState st) of
                  (frame : _rest) -> Just frame
                  [] -> Nothing)
        else do
          bytes <- mapM (\o -> peek (buf `plusPtr` o)) [0 .. fromIntegral n - 1]
          let chunk = map (toEnum . fromIntegral) (bytes :: [Word8])
              (st1, frames) = feedFrameChunk maxMcpFrameBytes st chunk
          case frames of
            (frame : rest) -> do
              putFrameState fd st1 { fsPending = rest }
              pure (Just frame)
            [] -> putFrameState fd st1 >> readChunk st1

-- | Compatibility reader in terms of 'recvBoundedLine': an oversized
-- frame yields a short NUL-prefixed sentinel line instead of the
-- dropped payload, which the JSON layer refuses fail-closed
-- (@-32700@ parse error) rather than dispatching a truncation. See
-- Note [W288-g09 bounded socket framing].
recvLine :: FdSock -> IO (Maybe String)
recvLine sock = do
  mframe <- recvBoundedLine sock
  pure (case mframe of
          Nothing -> Nothing
          Just (Right line) -> Just line
          Just (Left _over) -> Just "\NULoversized frame")
