-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
module Main where

import GHC.Exts (Addr#, Int#, Word#, plusAddr#, (-#))
import GHC.Internal.Types (IO(..), Int(..))

-- HELLO-PLUSADDR-RECUT execution fixture: plusAddr# on a static Addr#
-- observed through the H1 `capi write` path. Every offset derives from
-- the first write's byte count, a runtime value GHC cannot fold, so
-- plusAddr# survives in the JSTG at -O0 and -O1 (the test asserts its
-- presence, so the differential cannot pass vacuously). Module Main is
-- required: ADR 0015 allowlists only Main's CApi wrapper label.
-- Runtime offsets also dodge a native-oracle limitation (prior PA-7):
-- pinned GHC 9.14 on AArch64 fails to build a negative constant literal
-- offset at -O1 (check_off : -2 is out of 12 bit); this fixture claims
-- no more than native by never writing one. The fifth write includes
-- the NUL terminator (H2F-1: offset 3, count 3 -> 6c 6f 00).
foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

{-# NOINLINE bump #-}
bump :: Addr# -> Int# -> Addr#
bump a k = plusAddr# a k

-- Writes "hello" (offset 0, count 5), "lo" (offset 3, count 2),
-- "llo" (chained offsets 1+1, count 3), "llo" (offset 2, count 3),
-- "lo\0" (offset 3, count 3, terminator):
-- 68 65 6c 6c 6f 6c 6f 6c 6c 6f 6c 6c 6f 6c 6f 00.
main :: IO ()
main = IO (\s0 ->
  case c_write 1# "hello"# 5## of
    IO f1 -> case f1 s0 of
      (# s1, w1 #) -> case w1 of
        I# n ->
          case c_write 1# (bump "hello"# (n -# 2#)) 2## of
            IO f2 -> case f2 s1 of
              (# s2, _ #) ->
                case c_write 1# (bump (bump "hello"# (n -# 4#)) (n -# 4#)) 3## of
                  IO f3 -> case f3 s2 of
                    (# s3, _ #) ->
                      case c_write 1# (bump "hello"# (n -# 3#)) 3## of
                        IO f4 -> case f4 s3 of
                          (# s4, _ #) ->
                            case c_write 1# (bump "hello"# (n -# 2#)) 3## of
                              IO f5 -> case f5 s4 of
                                (# s5, _ #) -> (# s5, () #))
