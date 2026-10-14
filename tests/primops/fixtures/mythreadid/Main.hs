-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
module Main where

import GHC.Exts (Addr#, Int#, RealWorld, State#, Word#, (==#),
  myThreadId#, threadStatus#)
import GHC.Internal.Types (IO (..), Int)

-- First (and only) foreign import: the emitted label is
-- ghczuwrapperZC0ZCmainZCMainZCwrite, byte-identical to the H1 allowlisted
-- capi-write shape.
foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

-- Explicitly exported NOINLINE raw State# action with a stable chosen name;
-- the JVM --io entry points here directly (Main.probeAction), never at a
-- GHC-generated wrapper binder. Native runs Main.main normally.
-- The H1 write shim accepts STATIC literal addresses only, so the observed
-- triples are asserted by control flow: two exact (0,0,0) reads write the
-- pinned bytes, anything else writes FAIL. Native prints actuals; JVM
-- equality with native proves both exact triples end to end.
{-# NOINLINE probeAction #-}
probeAction :: State# RealWorld -> (# State# RealWorld, () #)
probeAction s0 =
  case myThreadId# s0 of
    (# s1, tid1 #) ->
      case myThreadId# s1 of
        (# s2, tid2 #) ->
          case threadStatus# tid1 s2 of
            (# s3, st1, cap1, lock1 #) ->
              case threadStatus# tid2 s3 of
                (# s4, st2, cap2, lock2 #) ->
                  case st1 ==# 0# of
                    1# -> case cap1 ==# 0# of
                      1# -> case lock1 ==# 0# of
                        1# -> case st2 ==# 0# of
                          1# -> case cap2 ==# 0# of
                            1# -> case lock2 ==# 0# of
                              1# -> ok s4
                              _ -> fail s4
                            _ -> fail s4
                          _ -> fail s4
                        _ -> fail s4
                      _ -> fail s4
                    _ -> fail s4
  where
    ok s = case c_write 1# "0,0,0\n"# 6## of
      IO f -> case f s of
        (# s', _ #) -> (# s', () #)
    fail s = case c_write 1# "FAIL\n"# 5## of
      IO f -> case f s of
        (# s', _ #) -> (# s', () #)

main :: IO ()
main = IO probeAction
