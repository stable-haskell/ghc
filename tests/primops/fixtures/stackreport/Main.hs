-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
module Main where

import GHC.Exts (Addr#, Int#, RealWorld, State#, ThreadId#, Word#, myThreadId#)
import GHC.Internal.Types (IO (..), Int)

-- Pinned Sync.hs:929-935 call shape: the target thread's ThreadId# via
-- myThreadId# into the unsafe ccall. NOINLINE keeps the site visible at
-- -O0/-O1 for the JSTG presence check.
foreign import ccall unsafe "reportStackOverflow" reportStackOverflow
  :: ThreadId# -> IO ()

-- Marker channel (mythreadid precedent): STATIC literal bytes on fd 1.
foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

-- Explicitly exported NOINLINE raw State# action with a stable chosen name;
-- the JVM --io entry points here directly (Main.probeAction). Native runs
-- Main.main normally.
--
-- Report, then continue: the SELF-CONTINUED marker on stdout proves the
-- call returned instead of exiting (natively the Haskell caller exits 2
-- only after the report; the report leg itself never exits).
{-# NOINLINE probeAction #-}
probeAction :: State# RealWorld -> (# State# RealWorld, () #)
probeAction s0 =
  case myThreadId# s0 of
    (# s1, tid #) ->
      case reportStackOverflow tid of
        IO f -> case f s1 of
          (# s2, () #) ->
            case c_write 1# "SELF-CONTINUED\n"# 15## of
              IO g -> case g s2 of
                (# s3, _ #) -> (# s3, () #)

main :: IO ()
main = IO probeAction
