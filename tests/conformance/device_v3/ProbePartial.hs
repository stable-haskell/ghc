-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- Device v3 native probe: a bad write first (pins errno=EBADF, proving the
-- short count preserves it), then two fixed 40000-byte writes on fd 1,
-- reporting each (ret, errno) on stderr (stdout is the pipe under test, so
-- the report cannot go there). Capture-then-print: the report Handle I/O
-- runs after the errno reads. Mirrored line for line by DeviceCheck probe
-- write-partial.
module Main where

import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import GHC.Exts (Addr#, Int#, Ptr (..), Word#)
import GHC.Internal.Foreign.C.Error (getErrno, Errno (..))
import GHC.Internal.IO (IO (..))
import Prelude (IO, Int (..), ($), (++), (>>), (>>=), show)
import System.IO (hPutStrLn, stderr)

foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

w :: Int# -> Addr# -> Word# -> IO Int
w fd addr n = IO (\s0 ->
  case c_write fd addr n of
    IO f -> case f s0 of
      (# s1, r #) -> (# s1, r #))

main :: IO ()
main = do
  _ <- w 99# "x"# 1##
  allocaBytes 40000 $ \(Ptr addr) -> do
    fillBytes (Ptr addr) 120 40000
    r0 <- w 1# addr 40000##
    Errno e0 <- getErrno
    r1 <- w 1# addr 40000##
    Errno e1 <- getErrno
    hPutStrLn stderr ("call=0 ret=" ++ show r0 ++ " errno=" ++ show e0)
    hPutStrLn stderr ("call=1 ret=" ++ show r1 ++ " errno=" ++ show e1)
