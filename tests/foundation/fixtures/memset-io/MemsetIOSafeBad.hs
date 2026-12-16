-- SPDX-License-Identifier: Apache-2.0
-- Pinned CLI evidence fixture (-): the same IO ()-typed memset shape
-- declared ccall safe. The "string.h" header form normalizes to the
-- bare label (pixel 893009f10 T16918a tuple), and no safe memset row
-- exists in foreignByteMemory at HEAD or at candidate revs
-- 62c653dc8/4c5acde28, so the compiler must refuse this file
-- fail-closed with ("ccall","safe","memset",[]) and emit no jar.
-- Compile-only; exercised by
-- tests/foundation/test_goal0037_memset_io_triad.py.
{-# LANGUAGE ForeignFunctionInterface #-}
module MemsetIOSafeBad where

import Foreign.Ptr (Ptr)
import Foreign.C.Types (CInt(..), CSize(..))

foreign import ccall safe "string.h" memset
  :: Ptr a -> CInt -> CSize -> IO ()

zeroMemory :: Ptr a -> CSize -> IO ()
zeroMemory dest nbytes = memset dest 0 (fromIntegral nbytes)
