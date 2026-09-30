-- SPDX-License-Identifier: Apache-2.0
-- Device v3 native probe: isatty answers + errno on a bad fd FIRST (pins
-- errno=EBADF then proves success preserves it) and fds 0, 1, 2.
-- Capture-then-print: Handle output between the calls would perturb errno.
module Main where

import Foreign.C.Types (CInt (..))
import GHC.Internal.Foreign.C.Error (getErrno, Errno (..))

foreign import ccall unsafe "isatty" c_isatty :: CInt -> IO CInt

probe :: CInt -> IO (CInt, CInt)
probe fd = do
  r <- c_isatty fd
  Errno e <- getErrno
  return (r, e)

line :: CInt -> (CInt, CInt) -> String
line fd (r, e) = "fd=" ++ show fd ++ " ret=" ++ show r ++ " errno=" ++ show e

main :: IO ()
main = do
  p99 <- probe 99
  p0 <- probe 0
  p1 <- probe 1
  p2 <- probe 2
  putStrLn (line 99 p99)
  putStrLn (line 0 p0)
  putStrLn (line 1 p1)
  putStrLn (line 2 p2)
