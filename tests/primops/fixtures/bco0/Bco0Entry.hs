-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | The REAL first BCO dialect program (0028-bco-dialect, PARTIAL DIALECT):
-- @newBCO#@ over exactly the two-op program @PUSH_G 0; ENTER@, wrapped with
-- @mkApUpd0#@ and forced through TWO @NOINLINE@ consumers.
--
-- Native instruction bytes (Word16 @[11,0,58]@ little-endian, NO
-- instruction-count prefix): @0b 00 00 00 3a 00@. Literals are empty; the
-- ptr table holds ONE boxed 'Int' 42; arity is 0; the bitmap is 8 zero
-- bytes (copied @Word64[0]@ stack slots, NOT a ptr-table bitmap).
--
-- This pinned GHC keeps no scalar byte write primops (only 'setByteArray#'
-- range fill), so the instruction bytes are painted with 'setByteArray#':
-- zero the whole array, then stamp @11#@ at offset 0 and @58#@ at offset 4.
-- Little-endian host assumed (the @jvm64@ machine profile is LE).
--
-- 'probeDoubleForce' and 'probePtrShare' are STAGED update/indirection
-- probes (second force shares the published indirection; both forces
-- observe pointer-identical values): typechecked now, executed in the
-- queued native/JVM legs only.
module Bco0Entry
  ( mkThunk
  , consume1
  , consume2
  , entry
  , probeDoubleForce
  , probePtrShare
  , probeEntry
  ) where

import GHC.Exts

-- | The six instruction bytes @0b 00 00 00 3a 00@.
{-# NOINLINE mkInstrs #-}
mkInstrs :: State# s -> (# State# s, ByteArray# #)
mkInstrs s0 = case newByteArray# 6# s0 of
  (# s1, mba #) -> case setByteArray# mba 0# 6# 0# s1 of
    s2 -> case setByteArray# mba 0# 1# 11# s2 of
      s3 -> case setByteArray# mba 4# 1# 58# s3 of
        s4 -> unsafeFreezeByteArray# mba s4

-- | Empty literals.
{-# NOINLINE mkLits #-}
mkLits :: State# s -> (# State# s, ByteArray# #)
mkLits s0 = case newByteArray# 0# s0 of
  (# s1, mba #) -> unsafeFreezeByteArray# mba s1

-- | The single-ptr table holding one boxed 'Int' 42.
{-# NOINLINE mkPtrs #-}
mkPtrs :: Int# -> State# s -> (# State# s, Array# Int #)
mkPtrs n s0 = case newArray# 1# (I# n) s0 of
  (# s1, marr #) -> unsafeFreezeArray# marr s1

-- | The 8 zero bitmap bytes.
{-# NOINLINE mkBitmap #-}
mkBitmap :: State# s -> (# State# s, ByteArray# #)
mkBitmap s0 = case newByteArray# 8# s0 of
  (# s1, mba #) -> case setByteArray# mba 0# 8# 0# s1 of
    s2 -> unsafeFreezeByteArray# mba s2

-- | The dialect BCO: @PUSH_G 0; ENTER@, arity 0.
{-# NOINLINE mkBco #-}
mkBco :: Int# -> State# s -> (# State# s, BCO #)
mkBco n s0 = case mkInstrs s0 of
  (# s1, instrs #) -> case mkLits s1 of
    (# s2, lits #) -> case mkPtrs n s2 of
      (# s3, ptrs #) -> case mkBitmap s3 of
        (# s4, bitmap #) -> newBCO# instrs lits ptrs 0# bitmap s4

-- | The updatable AP thunk over the dialect BCO (native @AP_UPD@ wrapper).
{-# NOINLINE mkThunk #-}
mkThunk :: Int# -> State# s -> (# State# s, Int #)
mkThunk n s0 = case mkBco n s0 of
  (# s1, bco #) -> case mkApUpd0# bco of
    (# v #) -> (# s1, v #)

-- | First NOINLINE consumer: forces the thunk, projects @Int#@.
{-# NOINLINE consume1 #-}
consume1 :: Int -> Int#
consume1 (I# i) = i +# 0#

-- | Second NOINLINE consumer: forces the thunk, keeps it boxed.
{-# NOINLINE consume2 #-}
consume2 :: Int -> Int
consume2 (I# i) = I# (i +# 0#)

-- | STAGED update/indirection probe: force the same thunk twice; the second
-- force must share the published indirection and observe the same value.
-- Typechecked now; executed in the queued legs only.
{-# NOINLINE probeDoubleForce #-}
probeDoubleForce :: Int -> Int#
probeDoubleForce t = case t of
  I# a -> case t of
    I# b -> a +# b

-- | STAGED pointer-sharing probe: both forces must observe
-- pointer-identical values (the published indirection target). Returns @1#@
-- on sharing, @0#@ otherwise. Typechecked now; executed in the queued legs
-- only.
{-# NOINLINE probePtrShare #-}
probePtrShare :: Int -> Int#
probePtrShare t = case t of
  v1@(I# _) -> case t of
    v2@(I# _) -> case reallyUnsafePtrEquality# v1 v2 of
      r -> r

-- | Entry-style selector for the queued JVM leg (entry-style corpus
-- fallback if the @--io@ 'Main' cannot link at queue time): builds the
-- thunk with 'runRW#' and forces it through consumer 0 ('consume1') or
-- consumer 1 ('consume2'). Expected @42#@ on both arms, both runtimes.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry s = case runRW# (mkThunk 42#) of
  (# _, t #) -> case s of
    0# -> consume1 t
    _ -> case consume2 t of I# i -> i

-- | STAGED probe selector for the queued legs: arm 0 runs
-- 'probeDoubleForce' (expected @84#@), arm @1@ runs 'probePtrShare'
-- (expected @1#@). Typechecked now; executed in the queued legs only.
{-# NOINLINE probeEntry #-}
probeEntry :: Int# -> Int#
probeEntry s = case runRW# (mkThunk 42#) of
  (# _, t #) -> case s of
    0# -> probeDoubleForce t
    _ -> probePtrShare t
