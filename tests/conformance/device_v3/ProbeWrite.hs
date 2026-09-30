-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- Device v3 native probe: write to a bad fd FIRST (pins errno=EBADF), then
-- fd 1 and fd 2. All six values are captured before any Handle output, so
-- the errno reads prove a successful write preserves (not clears) errno.
module Main where

import Foreign.C.Types (CInt (..))
import GHC.Exts (Addr#, Int#, Word#)
import GHC.Internal.Foreign.C.Error (getErrno, Errno (..))
import GHC.Internal.IO (IO (..))
import Prelude (IO, Int (..), putStrLn, (++), show, ($))

foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

w :: Int# -> Addr# -> Word# -> IO Int
w fd addr n = IO (\s0 ->
  case c_write fd addr n of
    IO f -> case f s0 of
      (# s1, r #) -> (# s1, r #))

main :: IO ()
main = do
  rb <- w 99# "out\n"# 4##
  Errno eb <- getErrno
  r1 <- w 1# "out\n"# 4##
  Errno e1 <- getErrno
  r2 <- w 2# "err\n"# 4##
  Errno e2 <- getErrno
  putStrLn ("fd=99 ret=" ++ show rb ++ " errno=" ++ show eb)
  putStrLn ("fd=1 ret=" ++ show r1 ++ " errno=" ++ show e1)
  putStrLn ("fd=2 ret=" ++ show r2 ++ " errno=" ++ show e2)
