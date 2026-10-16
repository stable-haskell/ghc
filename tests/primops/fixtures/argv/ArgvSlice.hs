-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
module ArgvSlice
  ( ordinaryArgs
  , fullArgs
  ) where

import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Prelude
import System.Environment (getArgs)

-- Program-argv acceptance slice (Goal 0028 packaging argv seam).
--
-- Pinned C shape (pinned-GHC rts/RtsFlags.c:2681-2685):
--   void getFullProgArgv(int *argc, char **argv[]);
-- with the guarded stores
--   if (argc) { *argc = full_prog_argc; }
--   if (argv) { *argv = full_prog_argv; }
-- (getProgArgv at RtsFlags.c:2643-2647 is the same shape over
-- prog_argc/prog_argv). The Goal 0028 frozen contract lowers both labels
-- to JSTG [addr,addr,VOID]->[] as ccall UNSAFE void(int*,char***); in
-- the first ordinary-args-only slice both labels serve the identical
-- captured argv and no GHC RTS-option parsing is claimed.
--
-- ordinaryArgs observes the ordinary surface (getArgs: program args
-- without argv0). fullArgs observes the raw full surface through the
-- FFI import under test, INCLUDING argv0 at index 0. The two lists
-- therefore differ by exactly the argv0 element on every leg; the
-- differential compares each section separately, never the two
-- sections against each other. The NULL-argv guard below is defensive
-- only (a live RTS never returns NULL here); it maps a null table to
-- the empty list rather than faulting the fixture.

foreign import ccall unsafe "getFullProgArgv" c_getFullProgArgv
  :: Ptr CInt -> Ptr (Ptr CString) -> IO ()

-- | Program arguments without argv0, via 'getArgs'.
ordinaryArgs :: IO [String]
ordinaryArgs = getArgs

-- | The full captured argv INCLUDING argv0, via the raw FFI import.
fullArgs :: IO [String]
fullArgs = alloca $ \argcPtr -> alloca $ \argvPtr -> do
  c_getFullProgArgv argcPtr argvPtr
  n <- peek argcPtr
  argv <- peek argvPtr
  if argv == nullPtr
    then return []
    else mapM peekCString =<< peekArray (fromIntegral n) argv
