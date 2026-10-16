-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..), unIO)
import GHC.Prim (whereFrom#)
import System.Environment (getArgs)

-- Opaque runtime producers. NOINLINE keeps the simplifier from seeing the
-- literals: without opacity, -O1 could case-of-known-constructor and
-- constant-fold the observed thunks into Cons. The observed thunks are
-- local lets directly over case binders (plus the frozen array), so they
-- can neither fold nor float to top level (their free variables never
-- leave scope). There are deliberately NO intermediate sibling lets
-- between the binders and the thunks (see the mkT0/mkTb/mkTm notes).
{-# NOINLINE opaqueI #-}
opaqueI :: Int
opaqueI = -1234567890123456789

{-# NOINLINE opaqueW #-}
opaqueW :: Word
opaqueW = maxBound

-- Application-thunk producers. Bodies are pure suspensions over their
-- arguments; observation strictly precedes any forcing in shared and
-- jvm-admit (nothing there ever forces an observed thunk), so both
-- backends observe dynamic UNEVALUATED suspensions, and size numerics
-- there agree cross-backend (native closure_sizeW_ over StgThunkHeader
-- versus the frozen JVM 2+ptrs+nonptrs rule -- see the README).
--
-- t0 = mkT0 i w: two full-word lanes (Int#, Word#), no pointers --
-- shape (0,2), native type 20 (THUNK_0_2), size 4. The lanes sit
-- DIRECTLY over the enclosing case binders i and w: there is no
-- sibling let to float out (the obs -O1 lesson: a CLOSED sibling RHS
-- floats to top level under -ffull-laziness, silently deleting a
-- lane) and no sibling to collapse in (the obs -O0 lesson:
-- single-use siblings float INTO the thunk body). Full laziness
-- cannot float t0 itself out (it mentions the local binders), and
-- even if -O1 unfolds mkT0's wrapper at the call site (measured -O1
-- behavior in the obs dumps despite NOINLINE), the unfolded body
-- still mentions i and w, so t0 stays (0,2).
{-# NOINLINE mkT0 #-}
mkT0 :: Int# -> Word# -> Int
mkT0 i w = I# (i +# word2Int# w)

-- tb = mkTb ba: one pointer lane (the runtime-frozen one-word
-- ByteArray# holding 42), zero non-pointer lanes -- shape (1,0),
-- native type 16 (THUNK_1_0), size 3. ByteArray# is an unlifted
-- GC-traced pointer, so a thunk capturing it keeps it alive from the
-- pointer section on both backends and unpackClosure# reports one
-- pointer. The shape is pinned by data dependence on IO-produced
-- state at every -O level (the accepted obs pin, minus the Int#
-- lane): the allocation cannot float or fold (state-threaded
-- primops, value unknowable until runtime), the primop read in
-- mkTb's body cannot resolve (a runtime array is not a constructor,
-- so no case-of-known-constructor), and floating the read itself out
-- of tb would speculate an unlifted (strict) value out of a
-- never-entered thunk, which GHC does not do. Wrapper unfolding is
-- harmless (the unfolded body still reads the local ba). The guard
-- reads the array through w64 (indexWord64Array#), a textually
-- different primop from mkTb's indexWordArray#, so the two reads
-- cannot CSE into one.
{-# NOINLINE mkTb #-}
mkTb :: ByteArray# -> Int
mkTb ba = case indexWordArray# ba 0# of w -> I# (word2Int# w)

-- tm = mkTm i ba: one pointer lane (the frozen array) plus one
-- full-word Int# lane -- shape (1,1), native type 19 (THUNK_1_1),
-- size 4. The identical accepted recipe as obs t1 (mkT1): same data
-- dependence, same float immunity, same CSE split from the guard.
{-# NOINLINE mkTm #-}
mkTm :: Int# -> ByteArray# -> Int
mkTm i ba = case indexWordArray# ba 0# of w -> I# (i +# word2Int# w)

-- Repeat-measurement probe for the jvm-admit stability leg.
-- NOINLINE keeps the call a call: the second t0 measurement goes
-- through remeasure while the first is a direct closureSize#, so the
-- two same-thunk measurements are textually distinct and the
-- simplifier's same-body CSE cannot silently unify them into one
-- evaluation (which would defang the stability check). The call
-- itself neither forces nor disturbs t0 -- closureSize# never
-- enters -- so both readings of the undisturbed thunk must agree.
{-# NOINLINE remeasure #-}
remeasure :: a -> Int
remeasure x = I# (closureSize# x)

-- One 8-byte word as an unsigned decimal. The 9.14 index primop returns
-- a narrow word, converted explicitly.
w64 :: ByteArray# -> Int# -> Word
w64 ba i = W# (word64ToWord# (indexWord64Array# ba i))

-- Raw whereFrom# over a caller-owned 72-byte pinned buffer (InfoProvEnt
-- layout: info @0, table_name @8, closure_desc u32 @16, label @32;
-- rts/include/rts/IPE.h, IpeOps.java OFF_*). Frozen-alias recipe
-- (UnpackClosureNativeMain.whereFromDesc): flag, desc, info echo
-- (word 0), table_name pointer (word 1), label pointer (word 4).
-- Pointer words are compared for equality within a run only
-- (shared-image pins), never across runs and never dereferenced:
-- literal entry bytes stay pinned by WhereFromThunkPapCheck (README).
whereFromEntry :: a -> IO (Int, Word, Word, Word, Word)
whereFromEntry x = IO $ \s0 ->
  case newPinnedByteArray# 72# s0 of
    (# s1, mba #) ->
      case unsafeFreezeByteArray# mba s1 of
        (# s2, ba #) ->
          case whereFrom# x (byteArrayContents# ba) s2 of
            (# s3, ok #) ->
              (# s3, (I# ok, desc ba, w64 ba 0#, w64 ba 1#, w64 ba 4#) #)
  where
    byteAt :: ByteArray# -> Int# -> Word#
    byteAt ba i = word8ToWord# (indexWord8Array# ba i)
    desc :: ByteArray# -> Word
    desc ba =
      let b0 = byteAt ba 16#
          b1 = uncheckedShiftL# (byteAt ba 17#) 8#
          b2 = uncheckedShiftL# (byteAt ba 18#) 16#
          b3 = uncheckedShiftL# (byteAt ba 19#) 24#
      in W# (b0 `or#` (b1 `or#` (b2 `or#` b3)))

-- Shared legs (native -O0/-O1 with -finfo-table-map; JVM -O1/-O0):
-- the full cross-backend differential -- whereFrom HIT on all three
-- thunks, the THUNK native-type shape rule (20 for (0,2), 16 for
-- (1,0), 19 for (1,1)), the pointer counts (0, 1, 1), AND the
-- closureSize# numerics (4, 3, 4). Native closureSize# exists in the
-- pin (stg_closureSizzezh over closure_sizeW_; fork changelog
-- "Added to GHC.Prim"), and its non-profiling rule
-- (sizeofW(StgThunk)+ptrs+nonptrs with the unconditional two-word
-- StgThunkHeader) agrees numerically with the frozen JVM rule, so
-- shared asserts sizes identically on both backends. The specialized
-- descs pin the full (ptrs, nonptrs) shape on both backends without
-- touching backend-defined header words or offsets. All thunks are
-- observed before any forcing (shared never forces anything), so
-- both backends observe dynamic UNEVALUATED suspensions. The diag
-- vector is bound BEFORE the predicate chain and every failure
-- carries it (deny): success legs keep exact stdout bytes and empty
-- stderr, while any RED retains all observed values together in the
-- stderr log. The one-word array is allocated and frozen by explicit
-- state-threaded primops (not an `IO ByteArray#` bind, which would
-- lean on levity-polymorphic bind; this form typechecks everywhere);
-- the observation program runs via unIO under the frozen binder. The
-- trailing box-value guard reads the array through w64 and pins the
-- payload VALUE (42) plus keeps the array observably live after
-- observation; the (1,0)/(1,1) SHAPES themselves are pinned by data
-- dependence on the array (see the mkTb/mkTm notes), not by demand.
-- Neither the guard nor diag ever forces a thunk.
shared :: IO ()
shared = case opaqueI of
  I# i -> case opaqueW of
    W# w -> IO $ \s0 ->
      case newByteArray# 8# s0 of
        (# s1, mba #) -> case writeWordArray# mba 0# 42## s1 of
          s2 -> case unsafeFreezeByteArray# mba s2 of
            (# s3, ba #) ->
              let t0 = mkT0 i w
                  tb = mkTb ba
                  tm = mkTm i ba
                  s0 = I# (closureSize# t0)
                  sb = I# (closureSize# tb)
                  sm = I# (closureSize# tm)
              in unIO (do
                (f0, d0, _, _, _) <- whereFromEntry t0
                (fb, db, _, _, _) <- whereFromEntry tb
                (fm, dm, _, _, _) <- whereFromEntry tm
                case unpackClosure# t0 of
                  (# _, _, ptrs0 #) -> case unpackClosure# tb of
                    (# _, _, ptrsb #) -> case unpackClosure# tm of
                      (# _, _, ptrsm #) ->
                        let p0sz = I# (sizeofArray# ptrs0)
                            pbsz = I# (sizeofArray# ptrsb)
                            pmsz = I# (sizeofArray# ptrsm)
                            diag = "thunksize:diag"
                              ++ " f0=" ++ show f0 ++ " d0=" ++ show d0
                              ++ " p0sz=" ++ show p0sz ++ " s0=" ++ show s0
                              ++ " fb=" ++ show fb ++ " db=" ++ show db
                              ++ " pbsz=" ++ show pbsz ++ " sb=" ++ show sb
                              ++ " fm=" ++ show fm ++ " dm=" ++ show dm
                              ++ " pmsz=" ++ show pmsz ++ " sm=" ++ show sm
                              ++ " bx=" ++ show (w64 ba 0#)
                            deny tag = error (tag ++ " " ++ diag)
                        in
                        if f0 /= 1
                          then deny "thunksize:wherefrom-t0-miss"
                          else if fb /= 1
                            then deny "thunksize:wherefrom-tb-miss"
                            else if fm /= 1
                              then deny "thunksize:wherefrom-tm-miss"
                              else if d0 /= 20
                                then deny "thunksize:desc-t0"
                                else if db /= 16
                                  then deny "thunksize:desc-tb"
                                  else if dm /= 19
                                    then deny "thunksize:desc-tm"
                                    else if p0sz /= 0
                                      then deny "thunksize:ptrs-t0"
                                      else if pbsz /= 1
                                        then deny "thunksize:ptrs-tb"
                                        else if pmsz /= 1
                                          then deny "thunksize:ptrs-tm"
                                          else if s0 /= 4
                                            then deny "thunksize:size-t0"
                                            else if sb /= 3
                                              then deny "thunksize:size-tb"
                                              else if sm /= 4
                                                then deny "thunksize:size-tm"
                                                else if w64 ba 0# /= 42
                                                  then deny "thunksize:box-value"
                                                  else putStrLn "thunksize:ok"
              ) s3

-- JVM-only size battery (never run natively -- the repeat-stability
-- leg is a JVM admission check; native numerics already run in
-- shared): closureSize# t0 measured TWICE (direct, then via the
-- NOINLINE remeasure probe so the two same-thunk readings cannot
-- CSE into one), tb, tm, plus the load-bearing box-value guard.
-- Both t0 readings must be 4: measurement disturbs nothing (no
-- attach growth, no state change between the interleaved tb/tm
-- readings). Any predicate failure carries the full
-- thunksize:jvm-diag vector on stderr; success bytes are unchanged.
jvmAdmit :: IO ()
jvmAdmit = case opaqueI of
  I# i -> case opaqueW of
    W# w -> IO $ \s0 ->
      case newByteArray# 8# s0 of
        (# s1, mba #) -> case writeWordArray# mba 0# 42## s1 of
          s2 -> case unsafeFreezeByteArray# mba s2 of
            (# s3, ba #) ->
              let t0 = mkT0 i w
                  tb = mkTb ba
                  tm = mkTm i ba
                  s0a = I# (closureSize# t0)
                  sb = I# (closureSize# tb)
                  sm = I# (closureSize# tm)
                  s0b = remeasure t0
              in unIO (do
                let diag = "thunksize:jvm-diag"
                      ++ " s0a=" ++ show s0a
                      ++ " sb=" ++ show sb
                      ++ " sm=" ++ show sm
                      ++ " s0b=" ++ show s0b
                      ++ " bx=" ++ show (w64 ba 0#)
                    deny tag = error (tag ++ " " ++ diag)
                if s0a /= 4
                  then deny "thunksize:jvm-size-t0"
                  else if sb /= 3
                    then deny "thunksize:jvm-size-tb"
                    else if sm /= 4
                      then deny "thunksize:jvm-size-tm"
                      else if s0b /= 4
                        then deny "thunksize:jvm-size-t0-repeat"
                        else if w64 ba 0# /= 42
                          then deny "thunksize:jvm-box-value"
                          else putStrLn "thunksize:jvm-admit-ok"
              ) s3

-- JVM-only refusal: force the (0,2) thunk, check the computed NUMERIC
-- result (proving genuine suspension -- the body really ran), then
-- measure the forced carrier with closureSize#, which must FAULT
-- (forced thunks are INDs and INDs refuse without chasing). Never
-- run natively: native closureSize# on an IND returns 2
-- (sizeofW(StgInd)) instead of faulting, so this mode diverges by
-- design. The ORIGINAL carrier reference is pinned in an owned
-- MutVar# (newMutVar# BEFORE forcing, readMutVar# AFTER): the cell
-- still designates the same heap object after the update, so the
-- saved reference measures the post-update IND.
--
-- Anti-demand mechanism (second IND round): the force goes through
-- the STATEFUL primop seq# (SeqOp, in scope via the whole-module
-- GHC.Exts import), consuming the post-store state s1:
-- `case seq# t0 s1 of (# s2, forced #)`. The strict use of t0
-- therefore lives INSIDE a state-threaded primop whose input token
-- is produced by the store -- floating the evaluation ahead of
-- newMutVar# would break State# linearity, so the simplifier
-- cannot do it. State-token data dependence is the only order the
-- simplifier must respect; a pure `case t0` carries no such
-- dependence and MAY be floated. The numeric case runs on the seq#
-- RETURN (forced), and the final readMutVar# consumes the
-- post-force state s2, so store -> force -> read -> measure is one
-- unbroken State# thread; `saved` is a fresh read result opaque to
-- case-binder substitution (never the I# Con).
--
-- Why the previous form failed (measured -O1 STG-final): with a
-- pure `case t0` force, demand analysis saw the strict use and the
-- simplifier produced `case mkT0 i w of t0 { __DEFAULT ->
-- case newMutVar# [t0 ...] ... }`. A case scrutinee is ALWAYS
-- entered to WHNF (__DEFAULT waives matching, never evaluation),
-- so mkT0 was forced BEFORE the store: the cell held the evaluated
-- I# Con and the leg would ADMIT with a Con size instead of
-- faulting on IND. Presence of store/force/read operations was
-- insufficient because the OPERAND was already evaluated. The
-- earlier as-pattern form was likewise WRONG: `case t0 of
-- t@(I# r)` binds t to the CASE RESULT (the evaluated I# Con) --
-- an as-pattern does not preserve the IND object.
--
-- Predicted -O1 STG shape (coordinator check): a local updatable
-- THUNK `t0 = mkT0 i w` (or its unfolded body, still mentioning
-- the local i/w binders) allocated and passed UNEVALUATED to
-- newMutVar#; NO case scrutinises t0/mkT0 ahead of the store; the
-- only strict use is `seq# t0 s1` (or its CorePrep-ordered case
-- equivalent); the numeric case scrutinises the seq# return; the
-- final readMutVar# consumes post-force state s2; closureSize#
-- applies to the read result `saved` with its Int# demanded via
-- show into the fallback putStrLn.
--
-- The expected value is opaqueI + word2Int# maxBound =
-- -1234567890123456789 + (-1). A wrong result errors WITHOUT the
-- refusal needles (fail-closed RED, carrying the observed value);
-- the fallback marker exists only to fail the run-admit check
-- loudly if the refusal ever stops firing.
jvmRefuseForced :: IO ()
jvmRefuseForced = case opaqueI of
  I# i -> case opaqueW of
    W# w ->
      let t0 = mkT0 i w
      in IO $ \s0 ->
        case newMutVar# t0 s0 of
          (# s1, mv #) ->
            -- Stateful force: seq# evaluates t0 to WHNF and threads
            -- the post-store state s1 into s2. The strict use cannot
            -- float ahead of the store (see the note above).
            case seq# t0 s1 of
              (# s2, forced #) ->
                case forced of
                  I# r ->
                    if I# r /= (-1234567890123456790)
                      then error ("thunksize:force-result r=" ++ show (I# r))
                      -- The size result is DEMANDED into the fallback output: a
                      -- wildcard-only case lets GHC dead-code-eliminate the pure
                      -- primop (measured obs lesson: jvmRefuseCaf/Pap rc0 with
                      -- exact fallback bytes and the operand absent from the
                      -- emitted code). Here the observation provably executes: on
                      -- the expected path it FAULTs first; on an admit bug the
                      -- printed size fails the nonzero-exit assertion honestly.
                      -- The operand is the SAVED MutVar# reference (post-update
                      -- IND), loaded with post-force state s2 -- never the seq#
                      -- return or a case binder (which is the I# Con).
                      else case readMutVar# mv s2 of
                        (# s3, saved #) ->
                          case closureSize# saved of
                            s -> unIO (putStrLn ("thunksize:forced-admitted " ++ show (I# s))) s3

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("jvm-admit" : _) -> jvmAdmit
    ("jvm-refuse-forced" : _) -> jvmRefuseForced
    _ -> shared
