-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module KeepAlivePinned (entry) where

import GHC.Exts

{-# NOINLINE roundTrip #-}
roundTrip :: Addr# -> State# RealWorld -> Int
roundTrip addr s0 =
  case writeWord8OffAddr# addr 0# (wordToWord8# 255##) s0 of
    s1 -> case writeWord8OffAddr# addr 1# (wordToWord8# 128##) s1 of
      s2 -> case readWord8OffAddr# addr 0# s2 of
        (# s3, lo #) -> case readWord8OffAddr# addr 1# s3 of
          (# _, hi #) ->
            I# (word2Int# (word8ToWord# lo)
                +# (256# *# word2Int# (word8ToWord# hi)))

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n =
  case runRW# (\s0 ->
    case newPinnedByteArray# 2# s0 of
      (# s1, mutable #) -> case unsafeFreezeByteArray# mutable s1 of
        (# s2, kept #) -> case byteArrayContents# kept of
          addr -> keepAlive# kept s2 (roundTrip addr)) of
    I# result -> result +# n
