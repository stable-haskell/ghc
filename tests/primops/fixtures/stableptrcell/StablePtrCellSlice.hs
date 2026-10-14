-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module StablePtrCellSlice
  ( spcBAElem, spcBAWord8, spcOffElem, spcOffWord8, spcEqDistinct, spcReplace
  ) where

import GHC.Exts

-- Entry-style differential workers for the L-StablePtr slice. Each worker
-- allocates a fresh 32-byte pinned array, transports StablePtr# values
-- through it, and folds ONLY scalar observables into one Int#: deRef'd
-- payload Ints and eqStablePtr# results (0/1). Raw StablePtr words and ids
-- are never observed: they differ across legs by construction.
-- State is threaded explicitly off realWorld# (no runRW#). All NOINLINE.
--
-- Cover map (all 12 slice primops + the S1 trio):
--   spcBAElem    write/read/indexStablePtrArray#            (458/428/398)
--   spcBAWord8   write/read/indexWord8ArrayAsStablePtr#     (474/444/414)
--   spcOffElem   write/read/indexStablePtrOffAddr#          (583/553/523)
--   spcOffWord8  write/read/indexWord8OffAddrAsStablePtr#   (599/569/539)
-- plus makeStablePtr#/deRefStablePtr#/eqStablePtr# throughout.
--
-- Offaddr index sequencing: a pure indexStablePtrOffAddr# can float over a
-- preceding write if it uses only the pre-write address. Each offaddr worker
-- therefore freezes the array after the writes and derives the index address
-- from byteArrayContents# of that post-write frozen array. This real state/data
-- dependency is preserved at O1; a value-identical self-subtraction is not
-- a barrier because GHC folds equal-argument IntSubOp applications.

{-# NOINLINE spcBAElem #-}
-- 2*v: read-deRef plus index-deRef over one element cell.
spcBAElem :: Int# -> Int#
spcBAElem v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case makeStablePtr# (I# v#) s1 of
    (# s2, sp #) -> case writeStablePtrArray# arr 1# sp s2 of
      s3 -> case readStablePtrArray# arr 1# s3 of
        (# s4, q #) -> case deRefStablePtr# q s4 of
          (# s5, I# r# #) -> case unsafeFreezeByteArray# arr s5 of
            (# s6, frozen #) ->
              case deRefStablePtr# (indexStablePtrArray# frozen 1#) s6 of
                (# _, I# x# #) -> r# +# x#

{-# NOINLINE spcBAWord8 #-}
-- 2*v+1: read-deRef plus index-deRef plus self-eq over one byte cell
-- (any in-span offset, aligned or not).
spcBAWord8 :: Int# -> Int# -> Int#
spcBAWord8 off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case makeStablePtr# (I# v#) s1 of
    (# s2, sp #) -> case writeWord8ArrayAsStablePtr# arr off# sp s2 of
      s3 -> case readWord8ArrayAsStablePtr# arr off# s3 of
        (# s4, q #) -> case deRefStablePtr# q s4 of
          (# s5, I# r# #) -> case unsafeFreezeByteArray# arr s5 of
            (# s6, frozen #) ->
              case deRefStablePtr# (indexWord8ArrayAsStablePtr# frozen off#) s6 of
                (# _, I# x# #) -> r# +# x# +# eqStablePtr# sp q

{-# NOINLINE spcOffElem #-}
-- 2*v+1: read-deRef plus index-deRef plus self-eq over one element cell.
spcOffElem :: Int# -> Int# -> Int#
spcOffElem ix# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case makeStablePtr# (I# v#) s1 of
      (# s2, sp #) -> case writeStablePtrOffAddr# addr ix# sp s2 of
        s3 -> case readStablePtrOffAddr# addr ix# s3 of
          (# s4, q #) -> case deRefStablePtr# q s4 of
            (# s5, I# r# #) -> case unsafeFreezeByteArray# arr s5 of
              (# s6, frozen #) -> case byteArrayContents# frozen of
                indexAddr -> case deRefStablePtr#
                    (indexStablePtrOffAddr# indexAddr ix#) s6 of
                  (# _, I# x# #) -> r# +# x# +# eqStablePtr# sp q

{-# NOINLINE spcOffWord8 #-}
-- 2*v+1: read-deRef plus index-deRef plus self-eq over one byte cell.
spcOffWord8 :: Int# -> Int# -> Int#
spcOffWord8 off# v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case makeStablePtr# (I# v#) s1 of
      (# s2, sp #) -> case writeWord8OffAddrAsStablePtr# addr off# sp s2 of
        s3 -> case readWord8OffAddrAsStablePtr# addr off# s3 of
          (# s4, q #) -> case deRefStablePtr# q s4 of
            (# s5, I# r# #) -> case unsafeFreezeByteArray# arr s5 of
              (# s6, frozen #) -> case byteArrayContents# frozen of
                indexAddr -> case deRefStablePtr#
                    (indexWord8OffAddrAsStablePtr# indexAddr off#) s6 of
                  (# _, I# x# #) -> r# +# x# +# eqStablePtr# sp q

{-# NOINLINE spcEqDistinct #-}
-- v+1: deRef plus self-eq (1) plus distinct-eq (0). Each makeStablePtr#
-- allocates a fresh carrier on both legs, so the two pointers differ even
-- though the payload values agree.
spcEqDistinct :: Int# -> Int#
spcEqDistinct v# = case makeStablePtr# (I# v#) realWorld# of
  (# s1, p #) -> case makeStablePtr# (I# v#) s1 of
    (# s2, q #) -> case deRefStablePtr# p s2 of
      (# _, I# r# #) -> r# +# eqStablePtr# p p +# eqStablePtr# p q

{-# NOINLINE spcReplace #-}
-- v+101: write, overwrite the same cell, read back the replacement and
-- check it against the second pointer (deRef + self-eq).
spcReplace :: Int# -> Int#
spcReplace v# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case makeStablePtr# (I# v#) s1 of
    (# s2, p #) -> case makeStablePtr# (I# (v# +# 100#)) s2 of
      (# s3, q #) -> case writeStablePtrArray# arr 0# p s3 of
        s4 -> case writeStablePtrArray# arr 0# q s4 of
          s5 -> case readStablePtrArray# arr 0# s5 of
            (# s6, r #) -> case deRefStablePtr# r s6 of
              (# _, I# x# #) -> x# +# eqStablePtr# r q
