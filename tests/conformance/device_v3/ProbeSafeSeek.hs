-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- Run with a six-byte regular file as stdin. Capture errno immediately
-- after each failed seek so output cannot change the observed error.
module Main (main) where

import Foreign.C.Error (eBADF, eINVAL, getErrno)
import Foreign.C.Types (CInt (..))
import System.Posix.Types (COff (..))

foreign import ccall safe "unistd.h lseek" seek
  :: CInt -> COff -> CInt -> IO COff

main :: IO ()
main = do
  end <- seek 0 (-1) 2
  wide <- seek 0 4294967303 0
  back <- seek 0 (-2) 1
  bad <- seek (-1) 0 0
  badErr <- getErrno
  invalid <- seek 0 0 99
  invalidErr <- getErrno
  position <- seek 0 0 1
  print [end, wide, back, bad, invalid, position]
  print (badErr == eBADF, invalidErr == eINVAL)
