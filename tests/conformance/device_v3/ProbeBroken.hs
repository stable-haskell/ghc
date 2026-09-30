-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- Device v3 native probe: hammer fd 1 with 64-byte writes until the first
-- -1 (at most 1024 writes), then report the last (ret, errno) on stderr
-- (stdout is the broken pipe under test, so the report cannot go there).
-- Capture-then-print: the report Handle I/O runs after the errno read.
-- Mirrored line for line by DeviceCheck probe write-broken.
module Main where

import Foreign.C.Types (CInt (..))
import GHC.Exts (Addr#, Int#, Word#)
import GHC.Internal.Foreign.C.Error (getErrno, Errno (..))
import GHC.Internal.IO (IO (..))
import Prelude (IO, Int (..), ($), (-), (==), (>>=), return, (++), show)
import System.IO (hPutStrLn, stderr)

foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

w :: Int# -> Addr# -> Word# -> IO Int
w fd addr n = IO (\s0 ->
  case c_write fd addr n of
    IO f -> case f s0 of
      (# s1, r #) -> (# s1, r #))

-- One 64-byte write per call; the driver loops up to 1024 times (64 KiB
-- total), stopping at the first -1. Looping keeps the source small.
loop :: Int -> Int -> CInt -> IO (Int, CInt)
loop 0 r e = return (r, e)
loop n _ _ = do
  r <- w 1# "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"# 64##
  Errno e <- getErrno
  if r == (-1) then return (r, e) else loop (n - 1) r e

main :: IO ()
main = do
  (r, e) <- loop 1024 0 0
  hPutStrLn stderr ("fd=1 ret=" ++ show r ++ " errno=" ++ show e)
