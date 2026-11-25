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
-- Note [JSON-RPC framing]): 'recvLine' hands the JSON layer bytes
-- 1:1 (@Word8@ to 'Char'), so invalid UTF-8 can never crash this layer
-- — it only shapes the characters the parser sees.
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
  ) where

import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Array (allocaArray, pokeArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peek)
import Data.Word (Word8)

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

-- | Read one newline-terminated line (without the newline). 'Nothing' on
-- EOF before any byte.
recvLine :: FdSock -> IO (Maybe String)
recvLine (FdSock fd) = go []
  where
    go acc = allocaArray 256 $ \buf -> do
      n <- c_read fd buf 256
      if n <= 0
        then pure (if null acc then Nothing else Just (reverse acc))
        else do
          bytes <- mapM (\o -> peek (buf `plusPtr` o)) [0 .. fromIntegral n - 1]
          let chars = map (toEnum . fromIntegral) (bytes :: [Word8])
          case break (== '\n') chars of
            (pre, _ : _) -> pure (Just (reverse acc ++ pre))
            (pre, []) -> go (reverse pre ++ acc)
