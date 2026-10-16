-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
module Main where

import GHC.Exts (Addr#, Int#, MVar#, RealWorld, State#, ThreadId#, Word#,
  fork#, newMVar#, putMVar#, takeMVar#)
import GHC.Internal.Types (IO (..), Int)

-- Same pinned import as Main.hs; here the tid names the parked child,
-- so the report exercises the target-not-current path end to end.
foreign import ccall unsafe "reportStackOverflow" reportStackOverflow
  :: ThreadId# -> IO ()

-- Marker channel (mythreadid precedent): STATIC literal bytes on fd 1.
foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

-- Cross-thread report: the parent reports the CHILD's tid while the child
-- parks on an empty MVar (initial stack only, deterministic size), then
-- releases it; the CROSS-CONTINUED marker after the rendezvous proves the
-- reporting call returned on the parent side. Deterministic: every
-- observable is ordered by the two MVars (fork-two precedent).
{-# NOINLINE probeAction #-}
probeAction :: State# RealWorld -> (# State# RealWorld, () #)
probeAction s0 =
  case newMVar# s0 of
    (# s1, gate #) ->
      case newMVar# s1 of
        (# s2, done #) ->
          case fork# (child gate done) s2 of
            (# s3, childTid #) ->
              case reportStackOverflow childTid of
                IO f -> case f s3 of
                  (# s4, () #) ->
                    case putMVar# gate () s4 of
                      s5 -> case takeMVar# done s5 of
                        (# s6, () #) ->
                          case c_write 1# "CROSS-CONTINUED\n"# 16## of
                            IO g -> case g s6 of
                              (# s7, _ #) -> (# s7, () #)

-- Parks until the parent has reported this thread's tid, then signals
-- completion. Never touches the report path itself.
{-# NOINLINE child #-}
child :: MVar# RealWorld () -> MVar# RealWorld ()
      -> State# RealWorld -> (# State# RealWorld, () #)
child gate done s0 =
  case takeMVar# gate s0 of
    (# s1, () #) -> case putMVar# done () s1 of
      s2 -> (# s2, () #)

main :: IO ()
main = IO probeAction
