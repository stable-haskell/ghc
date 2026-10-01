-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE MagicHash #-}
-- | SHOW-A1 D6e golden (EXPORT-B, F2): the trigger fires in alt and LNE
-- positions, with the expected tail threaded from the enclosing closure
-- type. Mirrors the Stack.Decode alternative-position corpus sites.
-- A direct let-body shape does not survive -O1 (strict lets case-ify,
-- lazy lets inline or float with their body); the let-body line shares
-- the alt mechanism and is pinned by the corpus census instead.
module EA1Alt (useAlt, useAltCo, useAltSame, useLne) where

import GHC.Exts (Char#, Int#, isTrue#, unsafeCoerce#, (+#), (==#))

{-# NOINLINE abot #-}
abot :: Int# -> Char#
abot n = if isTrue# (n ==# 0#) then error "zero" else error "other"

-- | Alt position: the erased empty case sits in a case alternative.
useAlt :: Int# -> Int# -> Int#
useAlt m n = case m of
  0# -> case abot n of {}
  _ -> n

{-# NOINLINE helper #-}
helper :: Int# -> Int#
helper n = n +# 1#

-- | Alt-position P5 isolation: the coercion erases, leaving a mismatched
-- call to a RETURNING callee; only P5 blocks, so it stays bare.
useAltCo :: Int# -> Int# -> Char#
useAltCo m n = case m of
  0# -> unsafeCoerce# (helper n)
  _ -> 'x'#

{-# NOINLINE botS #-}
botS :: Int# -> Char#
botS n = if isTrue# (n ==# 0#) then error "other" else error "zero"

-- | Alt scrutinee with a bound payload: the call below depends on the
-- alt-bound @z@, so GHC cannot float it out of the alternative.
data Box = B0 | B1 Int#

-- | Alt-position P4 isolation: a dead-end callee with MATCHING reps
-- stays a bare app.
useAltSame :: Box -> Int# -> Char#
useAltSame box n = case box of
  B0 -> 'x'#
  B1 z -> botS (z +# n)

-- | LNE position: the erased empty case sits in a join-bound closure
-- body. @j@ captures @m@ (stays local) and is tail-called twice
-- (stays a join point, not inlined).
useLne :: Int# -> Int# -> Int#
useLne m n =
  let j :: Int# -> Int#
      j x = case m of
        0# -> case abot x of {}
        _ -> x
   in case n of
        0# -> j n
        _ -> j (n +# 1#)
