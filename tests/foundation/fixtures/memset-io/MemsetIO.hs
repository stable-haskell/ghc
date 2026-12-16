-- SPDX-License-Identifier: Apache-2.0
-- Pinned CLI evidence fixture (+): the exact T16918a declaration
-- (IO ()-typed ccall unsafe memset, C return discarded, physical
-- result reps []). Pixel evidence (temurin-normal 893009f10,
-- T16918a FAIL) shows the "string.h" header form normalizes to the
-- bare label ("ccall","unsafe","memset",[]), so this syntax reaches
-- the foreignByteMemory rows. HEAD admits it via the RtsAddrDiscard
-- rows into ghcjvm.rts.MemMoveOps.fill (destination popped by the
-- caller); candidate revs 62c653dc8/4c5acde28 carry only the
-- addr-returning rows and refuse this shape with that tuple. Span
-- bounds, frozen/provenance and carrier checks stay in the RTS fill
-- leg. Compile-only; exercised by
-- tests/foundation/test_goal0037_memset_io_triad.py.
{-# LANGUAGE ForeignFunctionInterface #-}
module MemsetIO where

import Foreign.Ptr (Ptr, nullPtr)
import Foreign.C.Types (CInt(..), CSize(..))

foreign import ccall unsafe "string.h" memset
  :: Ptr a -> CInt -> CSize -> IO ()

zeroMemory :: Ptr a -> CSize -> IO ()
zeroMemory dest nbytes = memset dest 0 (fromIntegral nbytes)

-- A null destination at zero length is the exact-shape boundary the
-- RTS fill leg admits (zero-length fill on one-past-end/null spans is
-- refused or admitted by MemMoveOps, never by the foreign table).
zeroAtNull :: IO ()
zeroAtNull = zeroMemory nullPtr 0
