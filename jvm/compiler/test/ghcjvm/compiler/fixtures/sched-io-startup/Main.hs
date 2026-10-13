-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
module Main where

import GHC.Exts (Addr#, Int#, Word#)
import GHC.Internal.Types (IO (..), Int)

-- Sched-IO repair leg (Goal 0024): startup/wait/wakeup/exit stdout markers
-- through the one allowlisted capi unsafe write (H1 shape, sequenced four
-- times). Markers only: this exercises the production --io
-- startup/attach/run/shutdown lifecycle, not Haskell-level blocking (the
-- compiler admits no timer/NIO foreign op; wait/wakeup below are marker
-- bytes, not blocking primops).
foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

main :: IO ()
main = IO (\s0 ->
  case c_write 1# "sched startup\n"# 14## of
    IO f1 -> case f1 s0 of
      (# s1, _ #) -> case c_write 1# "sched wait\n"# 11## of
        IO f2 -> case f2 s1 of
          (# s2, _ #) -> case c_write 1# "sched wakeup\n"# 13## of
            IO f3 -> case f3 s2 of
              (# s3, _ #) -> case c_write 1# "sched exit\n"# 11## of
                IO f4 -> case f4 s3 of
                  (# s4, _ #) -> (# s4, () #))
