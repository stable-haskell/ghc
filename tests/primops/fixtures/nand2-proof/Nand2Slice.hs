-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | fetchNand generated-continuation differential workers (Goal 0024 NAND2
-- lane, Lane D proof prep for Lane B U2).
--
-- STATUS: blocked-on-nand-adoption. This file is authored for review and
-- parked unexecuted: NO GHC compilation or execution of this Haskell has
-- been performed in the authoring lane (Lane D constraint: no compilation
-- or execution of project code; coordinator runs all qualification). It
-- runs only after the coordinator-owned D5 NAND integration lands
-- (AtomicNandOps/AtomicNandResume/AtomicNandCheck, NandFamily,
-- primops/families/nand.json, the two Specs, registration, handler,
-- Loader rows, inventory, Make leaf, and memory-order row).
--
-- Lineage (retained, bytes verified by full SHA-256 at authoring time):
--
-- * D5 contract @/tmp/ROOT-NAND-TWO-NEXT-CONTRACT.md@
--   @224ab4672226a7402f145254e20801dee0b7afb0b13d5da0989a592d0b2b4fa2@
--   (matches the goal 0024 @SHA224ab467@ citation): ONLY
--   @fetchNandWordAddr#@ (3|2 [ADDR,WORD,VOID]->[VOID,WORD]) and
--   @fetchNandIntArray#@ (4|2 [UNLIFTED,INT,INT,VOID]->[VOID,INT]) as
--   handler-owned non-parking resumable SC RMW; @new=~(old&operand)@,
--   return OLD, one strong CX per entry, 3W/1R RETURN_POINT.
-- * @primops/vendor/primops.txt.pp@
--   @8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a@
--   (exact match of the D5 binding; @fetchNandIntArray#@ :2355-2363,
--   @fetchNandWordAddr#@ :2555-2563, GenPrimOp, ReadWriteEffect,
--   full barrier, array index in machine words).
-- * ADR 0022 @803a76c2e5e41eb39c8f6c20b7de7023e4ae2452cc2e968e32fdbdd03e0d8650@
--   (exact match of the D5 binding; Nand held, later needs
--   @new=~(old&operand)@, old return, one successful volatile CX).
-- * Worker idiom: @OffAddrAtomicSlice@
--   @6ebfc5fb10812e92dafd918bc0186f9dc97f4f159bf53bc87d248e1036c241b7@
--   (entry-style @Int# -> Int#@ NOINLINE workers, fresh 32-byte pinned
--   array, explicit @realWorld#@ threading, @touch#@, witness fold) and
--   @ByteArrayAtomicSlice@
--   @dd3fc6a305f85e2bc722fbf238c10b1d445ad11a256c801202f767384e1942b7@.
-- * Proof-staging shape: retained Lane B STRUCT/MEM180 outputs
--   (@VecStruct*@ model/entry/bounce, MEM180
--   slice/entry/native-main/scalar-model/driver), read-only.
--
-- Worker protocol: every worker takes its NAND operand as the @Int#@
-- argument, allocates a fresh 32-byte array (4 word cells, indices 0-3),
-- writes the pinned init, performs the fetchNand op(s), takes a final
-- read, and folds the old witness(es) plus the final value into one @Int#@
-- with wrapping '+#'. Any old/new skew, continuation misdelivery (the old
-- witness must arrive exactly once through the generated @(# s, r #)@
-- continuation), or rep confusion changes the fold and fails the corpus.
-- Sequential workers chain two NANDs; sentinel workers additionally fold
-- @==#@ checks over adjacent-cell sentinels (each 1 when intact).
-- All inits and operands are in-bounds, 8-aligned, single-threaded heap or
-- pinned cells. Resume control path (JVM, from the frozen emitter
-- seed): the compiler seeds the witness slot @w[2]@ with 0, so
-- zero-init arms succeed on the first strong CX while nonzero-init
-- arms lose once, YIELD, and succeed on the witnessed retry — all
-- deterministic single-threaded. The fold observes old/new values
-- only, so both paths agree; the JVM profile is fail-closed on
-- invalid storage while native bounds are unchecked, so faulting
-- arms would diverge by design and are absent; negatives stay with
-- the RTS legs per D5.
--
-- Claim boundary: sequential success-path old/new exactness plus
-- generated return-continuation delivery. Retry/YIELD/resume-continuation
-- liveness, SC/ordering, contention linearization, negatives, and mixed
-- native/Pin paths stay owned by the RTS/Check legs and the coordinator
-- per D5 discriminators 2-5. There is no Bounce twin: NAND has no
-- deterministic Haskell-level yield trigger (unlike STRUCT's MVar twin),
-- so a live-across-resume Haskell probe would be nondeterministic by
-- design. See fixtures @README.md@.
module Nand2Slice
  ( -- Heap-array singles (index 0).
    nhZero, nhOnes, nhMax, nhMin, nhAlt0, nhAlt1
    -- Pinned-array singles (index 0).
  , npZero, npOnes, npMax, npMin, npAlt0, npAlt1
    -- Nonzero-index singles.
  , nxHeap2, nxPin3
    -- Live pinned Addr singles (lane 0).
  , naZero, naOnes, naMax, naMin, naAlt0, naAlt1
    -- Sequential double-NAND workers.
  , nsHeap, nsPin, nsAddr
    -- Adjacent-cell sentinel workers.
  , ngHeap, ngAddr
  ) where

import GHC.Exts
  ( Addr#, Int#, Word#, State#, RealWorld, MutableByteArray#
  , fetchNandIntArray#, fetchNandWordAddr#
  , atomicReadIntArray#, readIntArray#, writeIntArray#
  , atomicReadWordAddr#, atomicWriteWordAddr#
  , newByteArray#, newPinnedByteArray#, mutableByteArrayContents#
  , plusAddr#, touch#, realWorld#
  , int2Word#, word2Int#
  , (+#), (-#), (==#)
  )

-- ---------------------------------------------------------------------------
-- Heap-array singles: fresh 32-byte heap array, target word index 0.
-- ---------------------------------------------------------------------------

{-# NOINLINE nhZero #-}
nhZero :: Int# -> Int#
nhZero k# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# 0# s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE nhOnes #-}
nhOnes :: Int# -> Int#
nhOnes k# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# (-1#) s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE nhMax #-}
nhMax :: Int# -> Int#
nhMax k# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# 9223372036854775807# s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE nhMin #-}
nhMin :: Int# -> Int#
nhMin k# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# (-9223372036854775807# -# 1#) s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE nhAlt0 #-}
nhAlt0 :: Int# -> Int#
nhAlt0 k# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# 1085102592571150095# s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE nhAlt1 #-}
nhAlt1 :: Int# -> Int#
nhAlt1 k# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# (-1085102592571150096#) s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

-- ---------------------------------------------------------------------------
-- Pinned-array singles: fresh 32-byte pinned array, target word index 0.
-- ---------------------------------------------------------------------------

{-# NOINLINE npZero #-}
npZero :: Int# -> Int#
npZero k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# 0# s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE npOnes #-}
npOnes :: Int# -> Int#
npOnes k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# (-1#) s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE npMax #-}
npMax :: Int# -> Int#
npMax k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# 9223372036854775807# s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE npMin #-}
npMin :: Int# -> Int#
npMin k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# (-9223372036854775807# -# 1#) s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE npAlt0 #-}
npAlt0 :: Int# -> Int#
npAlt0 k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# 1085102592571150095# s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE npAlt1 #-}
npAlt1 :: Int# -> Int#
npAlt1 k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# (-1085102592571150096#) s1 of
    s2 -> case fetchNandIntArray# arr 0# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 0# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

-- ---------------------------------------------------------------------------
-- Nonzero-index singles (D5: index is in machine words).
-- ---------------------------------------------------------------------------

{-# NOINLINE nxHeap2 #-}
nxHeap2 :: Int# -> Int#
nxHeap2 k# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 2# (-1085102592571150096#) s1 of
    s2 -> case fetchNandIntArray# arr 2# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 2# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

{-# NOINLINE nxPin3 #-}
nxPin3 :: Int# -> Int#
nxPin3 k# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 3# 9223372036854775807# s1 of
    s2 -> case fetchNandIntArray# arr 3# k# s2 of
      (# s3, old# #) -> case atomicReadIntArray# arr 3# s3 of
        (# s4, new# #) -> case touch# arr s4 of
          _ -> old# +# new#

-- ---------------------------------------------------------------------------
-- Live pinned Addr singles: target is word lane 0 of a fresh 32-byte pinned
-- array; the address itself is the lane (no offset operand).
-- ---------------------------------------------------------------------------

{-# NOINLINE naZero #-}
naZero :: Int# -> Int#
naZero m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 0#) s1 of
      s2 -> case fetchNandWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE naOnes #-}
naOnes :: Int# -> Int#
naOnes m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# (-1#)) s1 of
      s2 -> case fetchNandWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE naMax #-}
naMax :: Int# -> Int#
naMax m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 9223372036854775807#) s1 of
      s2 -> case fetchNandWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE naMin #-}
naMin :: Int# -> Int#
naMin m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# (-9223372036854775807# -# 1#)) s1 of
      s2 -> case fetchNandWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE naAlt0 #-}
naAlt0 :: Int# -> Int#
naAlt0 m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 1085102592571150095#) s1 of
      s2 -> case fetchNandWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

{-# NOINLINE naAlt1 #-}
naAlt1 :: Int# -> Int#
naAlt1 m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# (-1085102592571150096#)) s1 of
      s2 -> case fetchNandWordAddr# addr (int2Word# m#) s2 of
        (# s3, w# #) -> case atomicReadWordAddr# addr s3 of
          (# s4, r# #) -> case touch# arr s4 of
            _ -> word2Int# w# +# word2Int# r#

-- ---------------------------------------------------------------------------
-- Sequential double-NAND workers: the first operand is the pinned ALT0
-- constant, the second is the Int# argument. Both old witnesses plus the
-- final value stay live in the fold.
-- ---------------------------------------------------------------------------

{-# NOINLINE nsHeap #-}
nsHeap :: Int# -> Int#
nsHeap k2# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# 0# s1 of
    s2 -> case fetchNandIntArray# arr 0# 1085102592571150095# s2 of
      (# s3, old1# #) -> case fetchNandIntArray# arr 0# k2# s3 of
        (# s4, old2# #) -> case atomicReadIntArray# arr 0# s4 of
          (# s5, new# #) -> case touch# arr s5 of
            _ -> old1# +# old2# +# new#

{-# NOINLINE nsPin #-}
nsPin :: Int# -> Int#
nsPin k2# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 0# 0# s1 of
    s2 -> case fetchNandIntArray# arr 0# 1085102592571150095# s2 of
      (# s3, old1# #) -> case fetchNandIntArray# arr 0# k2# s3 of
        (# s4, old2# #) -> case atomicReadIntArray# arr 0# s4 of
          (# s5, new# #) -> case touch# arr s5 of
            _ -> old1# +# old2# +# new#

{-# NOINLINE nsAddr #-}
nsAddr :: Int# -> Int#
nsAddr m2# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# addr (int2Word# 0#) s1 of
      s2 -> case fetchNandWordAddr# addr (int2Word# 1085102592571150095#) s2 of
        (# s3, w1# #) -> case fetchNandWordAddr# addr (int2Word# m2#) s3 of
          (# s4, w2# #) -> case atomicReadWordAddr# addr s4 of
            (# s5, r# #) -> case touch# arr s5 of
              _ -> word2Int# w1# +# word2Int# w2# +# word2Int# r#

-- ---------------------------------------------------------------------------
-- Adjacent-cell sentinel workers: the NAND target sits between two pinned
-- sentinel cells; any clobber of a neighbor changes the fold. Heap target
-- is word index 2 (guards 1 and 3); Addr target is lane 0 (guards +8, +16).
-- ---------------------------------------------------------------------------

{-# NOINLINE ngHeap #-}
ngHeap :: Int# -> Int#
ngHeap k# = case newByteArray# 32# realWorld# of
  (# s1, arr #) -> case writeIntArray# arr 1# 1111111111111111111# s1 of
    s2 -> case writeIntArray# arr 3# 2222222222222222222# s2 of
      s3 -> case writeIntArray# arr 2# 0# s3 of
        s4 -> case fetchNandIntArray# arr 2# k# s4 of
          (# s5, old# #) -> case atomicReadIntArray# arr 2# s5 of
            (# s6, new# #) -> case readIntArray# arr 1# s6 of
              (# s7, g1# #) -> case readIntArray# arr 3# s7 of
                (# s8, g3# #) -> case touch# arr s8 of
                  _ -> old# +# new# +# (g1# ==# 1111111111111111111#) +# (g3# ==# 2222222222222222222#)

{-# NOINLINE ngAddr #-}
ngAddr :: Int# -> Int#
ngAddr m# = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case atomicWriteWordAddr# (addr `plusAddr#` 8#) (int2Word# 1111111111111111111#) s1 of
      s2 -> case atomicWriteWordAddr# (addr `plusAddr#` 16#) (int2Word# 2222222222222222222#) s2 of
        s3 -> case atomicWriteWordAddr# addr (int2Word# 0#) s3 of
          s4 -> case fetchNandWordAddr# addr (int2Word# m#) s4 of
            (# s5, w# #) -> case atomicReadWordAddr# addr s5 of
              (# s6, r# #) -> case atomicReadWordAddr# (addr `plusAddr#` 8#) s6 of
                (# s7, g1# #) -> case atomicReadWordAddr# (addr `plusAddr#` 16#) s7 of
                  (# s8, g3# #) -> case touch# arr s8 of
                    _ -> word2Int# w# +# word2Int# r#
                      +# (word2Int# g1# ==# 1111111111111111111#)
                      +# (word2Int# g3# ==# 2222222222222222222#)
