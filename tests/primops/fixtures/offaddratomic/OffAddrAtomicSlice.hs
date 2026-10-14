-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddrAtomicSlice
  ( rwW, casWinW, casLoseW, xchgW, addW, addWrapW, subW, subWrapW
  , andW, orW, xorW, seqW
  ) where

import GHC.Exts
  ( Addr#, Int#, Word#, State#, RealWorld, MutableByteArray#
  , atomicReadWordAddr#, atomicWriteWordAddr#, atomicCasWordAddr#
  , atomicExchangeWordAddr#
  , fetchAddWordAddr#, fetchSubWordAddr#
  , fetchAndWordAddr#, fetchOrWordAddr#, fetchXorWordAddr#
  , int2Word#, word2Int#
  , (+#), (-#)
  , newPinnedByteArray#, mutableByteArrayContents#, touch#, realWorld#
  )

-- Entry-style differential workers for the W6 OFFADDRATOMIC slice. Each
-- worker allocates a fresh 32-byte pinned array, operates on the word
-- lane at offset 0 (pinned payloads are 8-aligned on 64-bit GHC; the
-- address itself is the lane, there is no offset operand), and folds
-- witnesses plus the final read into one Int# (any witness/value skew
-- changes the sum and fails the corpus). State is threaded explicitly
-- off realWorld# (no runRW#); the array is touch#d so the lane stays
-- live. All NOINLINE.

{-# NOINLINE rwW #-}
rwW :: Int# -> Int#
rwW v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# v#) s1 of
      s2 -> case atomicReadWordAddr# addr s2 of
        (# s3, r# #) -> case touch# arr s3 of
          _ -> word2Int# r#

{-# NOINLINE casWinW #-}
casWinW :: Int# -> Int#
casWinW new# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 41#) s1 of
      s2 -> case atomicCasWordAddr# addr (int2Word# 41#) (int2Word# new#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE casLoseW #-}
casLoseW :: Int# -> Int#
casLoseW bad# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 17#) s1 of
      s2 -> case atomicCasWordAddr# addr (int2Word# bad#) (int2Word# 18#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE xchgW #-}
xchgW :: Int# -> Int#
xchgW new# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 5#) s1 of
      s2 -> case atomicExchangeWordAddr# addr (int2Word# new#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE addW #-}
addW :: Int# -> Int#
addW k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 10#) s1 of
      s2 -> case fetchAddWordAddr# addr (int2Word# k#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE addWrapW #-}
addWrapW :: Int# -> Int#
addWrapW k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 9223372036854775807#) s1 of
      s2 -> case fetchAddWordAddr# addr (int2Word# k#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE subW #-}
subW :: Int# -> Int#
subW k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 10#) s1 of
      s2 -> case fetchSubWordAddr# addr (int2Word# k#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE subWrapW #-}
subWrapW :: Int# -> Int#
subWrapW k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr ->
      let minW# = int2Word# (-9223372036854775807# -# 1#)
      in case atomicWriteWordAddr# addr minW# s1 of
        s2 -> case fetchSubWordAddr# addr (int2Word# k#) s2 of
          (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
            (# s4, r# #) -> case touch# arr s4 of
              _ -> word2Int# w# +# word2Int# r#

-- Bitwise workers share the 0xFF00FF00FF00FF00 base (as Int# bits).
{-# NOINLINE andW #-}
andW :: Int# -> Int#
andW m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# (-72057594037927936#)) s1 of
      s2 -> case fetchAndWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE orW #-}
orW :: Int# -> Int#
orW m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# (-72057594037927936#)) s1 of
      s2 -> case fetchOrWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE xorW #-}
xorW :: Int# -> Int#
xorW m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# (-72057594037927936#)) s1 of
      s2 -> case fetchXorWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

-- All-9 chain: write, read, CAS (expects the seed, wins), exchange,
-- add, sub, and, or, xor, then a final read. Every witness stays live
-- in the folded sum, so any op-confusion mutant changes the output.
{-# NOINLINE seqW #-}
seqW :: Int# -> Int#
seqW seed# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# seed#) s1 of
      s2 -> case atomicReadWordAddr# addr s2 of
        (# s3, r0# #) ->
          case atomicCasWordAddr# addr (int2Word# seed#) (int2Word# 100#) s3 of
            (# s4, c0# #) ->
              case atomicExchangeWordAddr# addr (int2Word# 200#) s4 of
                (# s5, x0# #) ->
                  case fetchAddWordAddr# addr (int2Word# 10#) s5 of
                    (# s6, a0# #) ->
                      case fetchSubWordAddr# addr (int2Word# 4#) s6 of
                        (# s7, s0# #) ->
                          case fetchAndWordAddr# addr (int2Word# 255#) s7 of
                            (# s8, n0# #) ->
                              case fetchOrWordAddr# addr (int2Word# 256#) s8 of
                                (# s9, o0# #) ->
                                  case fetchXorWordAddr# addr (int2Word# 511#) s9 of
                                    (# s10, e0# #) ->
                                      case atomicReadWordAddr# addr s10 of
                                        (# s11, r1# #) -> case touch# arr s11 of
                                          _ -> word2Int# r0# +# word2Int# c0#
                                            +# word2Int# x0# +# word2Int# a0#
                                            +# word2Int# s0# +# word2Int# n0#
                                            +# word2Int# o0# +# word2Int# e0#
                                            +# word2Int# r1#
