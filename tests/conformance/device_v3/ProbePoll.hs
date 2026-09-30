-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- Device v3 native probe: fdReady matrix on std fds plus bad-fd cells.
-- (The Java row refuses unknown fds, so the differential compares the
-- shared cells and asserts the Java refusal separately.)
-- A bad-fd write first pins errno=EBADF; fdReady preserves errno, so every
-- line below must show errno=9. Capture-then-print: Handle output between
-- the calls would perturb errno.
module Main where

import Data.Int (Int64)
import Foreign.C.Types (CBool (..), CInt (..))
import GHC.Exts (Addr#, Int#, Word#)
import GHC.Internal.Foreign.C.Error (getErrno, Errno (..))
import GHC.Internal.IO (IO (..))

foreign import ccall unsafe "fdReady" c_fdReady :: CInt -> CBool -> Int64 -> CBool -> IO CInt

foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

prime :: IO ()
prime = IO (\s0 ->
  case c_write 99# "out\n"# 4## of
    IO f -> case f s0 of
      (# s1, _ #) -> (# s1, () #))

probe :: String -> CInt -> CBool -> Int64 -> IO String
probe tag fd wr msecs = do
  r <- c_fdReady fd wr msecs 0
  Errno e <- getErrno
  return (tag ++ " ret=" ++ show r ++ " errno=" ++ show e)

main :: IO ()
main = do
  prime
  l0 <- probe "read-fd0-poll" 0 0 0
  l1 <- probe "read-fd1-poll" 1 0 0
  l2 <- probe "read-fd2-poll" 2 0 0
  l3 <- probe "write-fd0-poll" 0 1 0
  l4 <- probe "write-fd1-poll" 1 1 0
  l5 <- probe "write-fd2-poll" 2 1 0
  l6 <- probe "read-fd0-wait100" 0 0 100
  l7 <- probe "badfd-read" 99 0 0
  l8 <- probe "badfd-write" 99 1 0
  putStrLn l0
  putStrLn l1
  putStrLn l2
  putStrLn l3
  putStrLn l4
  putStrLn l5
  putStrLn l6
  putStrLn l7
  putStrLn l8
