-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))
import GHC.Prim (whereFrom#)
import System.Environment (getArgs)

-- Opaque runtime producers. NOINLINE keeps the simplifier from seeing the
-- literals: without opacity, -O1 could case-of-known-constructor and
-- constant-fold the observed thunks into Cons. The observed thunks are
-- local lets over case binders and local lets, so they can neither fold
-- nor float to top level (their free variables never leave scope).
{-# NOINLINE opaqueI #-}
opaqueI :: Int
opaqueI = -1234567890123456789

{-# NOINLINE opaqueW #-}
opaqueW :: Word
opaqueW = maxBound

{-# NOINLINE opaqueB #-}
opaqueB :: Int
opaqueB = 42

-- Application-thunk producers. NOINLINE keeps every application a genuine
-- heap suspension with exactly the argument payload: the bodies are never
-- entered (observation strictly precedes any forcing -- nothing in this
-- program ever forces an observed thunk), so only the argument shape
-- matters. t1/t2 below map to (1,1)/(0,2) THUNKs on both backends.
{-# NOINLINE mkT1 #-}
mkT1 :: Int# -> Int -> Int
mkT1 i b = case b of I# x -> I# (i +# x)

{-# NOINLINE mkT2 #-}
mkT2 :: Int# -> Word# -> Int
mkT2 i w = I# (i +# word2Int# w)

-- Non-trivial local box. `let box = mkBox opaqueB` can neither inline
-- the producer (NOINLINE) nor vanish (an application). The trailing
-- `box /= 42` guard in shared/jvmAdmit is load-bearing for t1's shape:
-- it is a second, strict, observable use of box sequenced after all
-- observation, and it pins box as a sibling let-bound closure captured
-- by t1 -- hence t1 is a genuine (1,1). Without it, single-use box
-- collapses into t1's body at both levels (measured native-O0 RED root
-- cause, phase-1 dumps /tmp/obs-dump-20261016: O0 STG nests the
-- `t1_shared_sat = mkBox opaqueB` application inside t1's body, leaving
-- t1 with free vars {i}; O1 STG evaluates $wmkBox strictly inside t1's
-- body, again free vars {i}), leaving a genuine (0,1) (desc 17,
-- ptrs 0). With two uses -- one lazy capture inside the never-entered
-- t1, one strict demand after observation -- float-in has no single
-- inward target (O0), and the O1 inliner will not duplicate a
-- non-trivial thunk RHS at two sites (it would duplicate allocation
-- and work); NOINLINE opacity on mkBox/opaqueB further blocks
-- case-of-known-constructor through the producer, and floating box
-- outward past the case binders would still leave it a local let-bound
-- variable captured by reference. Binding box directly to the
-- top-level id would let the simplifier substitute the static id and
-- shrink t1 to (0,1). box is forced only by the trailing guard, after
-- all observation; t1/t2 themselves are never forced anywhere in this
-- program, so no IND can arise from observation.
{-# NOINLINE mkBox #-}
mkBox :: Int -> Int
mkBox x = x

-- A genuine top-level CAF: nullary, NOINLINE producer application, and
-- the CAF id itself NOINLINE so use sites cannot inline the application
-- and observe a dynamic thunk instead. Never forced before observation:
-- the refusal mode references it only from unpackClosure#, which never
-- evaluates its argument.
{-# NOINLINE mkCaf #-}
mkCaf :: Int# -> Int
mkCaf n = I# (n +# 1#)

{-# NOINLINE caf #-}
caf :: Int
caf = mkCaf 41#

-- Distinct PAP-body operators (NOINLINE, distinct code). The PAP legs
-- observe fun-values (lambdas), which allocate directly as Pap objects;
-- forced under-application suspensions would IND on JVM, and IND
-- observation is not claimed, so the fixture never forces for PAPs.
{-# NOINLINE addC #-}
addC :: Int -> Int -> Int
addC (I# a) (I# b) = I# (a +# b)

{-# NOINLINE mulC #-}
mulC :: Int -> Int -> Int
mulC (I# a) (I# b) = I# (a *# b)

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
-- whereFrom HIT on both thunks, the THUNK native-type shape rule
-- (19 for (1,1), 20 for (0,2)), and the pointer counts (1, 0). The
-- specialized descs pin the full (ptrs, nonptrs) shape on both backends
-- without touching backend-defined header words, sizes, or offsets.
-- Both thunks are observed before any forcing (t1/t2 are never forced
-- anywhere in this program), so both backends observe dynamic
-- UNEVALUATED suspensions. The diag vector is bound BEFORE the
-- predicate chain and every failure carries it (deny): success legs
-- keep exact stdout bytes and empty stderr, while any RED retains all
-- observed values together in the stderr log. The trailing box-value
-- guard is load-bearing for t1's (1,1) shape (see the mkBox note).
shared :: IO ()
shared = case opaqueI of
  I# i -> case opaqueW of
    W# w -> let box = mkBox opaqueB
                t1 = mkT1 i box
                t2 = mkT2 i w
            in do
              (f1, d1, _, _, _) <- whereFromEntry t1
              (f2, d2, _, _, _) <- whereFromEntry t2
              case unpackClosure# t1 of
                (# _, _, ptrs1 #) -> case unpackClosure# t2 of
                  (# _, _, ptrs2 #) ->
                    let p1sz = I# (sizeofArray# ptrs1)
                        p2sz = I# (sizeofArray# ptrs2)
                        diag = "thunkobs:diag"
                          ++ " f1=" ++ show f1 ++ " d1=" ++ show d1
                          ++ " p1sz=" ++ show p1sz
                          ++ " f2=" ++ show f2 ++ " d2=" ++ show d2
                          ++ " p2sz=" ++ show p2sz
                          ++ " bx=" ++ show box
                        deny tag = error (tag ++ " " ++ diag)
                    in
                    if f1 /= 1
                      then deny "thunkobs:wherefrom-t1-miss"
                      else if f2 /= 1
                        then deny "thunkobs:wherefrom-t2-miss"
                        else if d1 /= 19
                          then deny "thunkobs:desc-t1"
                          else if d2 /= 20
                            then deny "thunkobs:desc-t2"
                            else if p1sz /= 1
                              then deny "thunkobs:ptrs-t1"
                              else if p2sz /= 0
                                then deny "thunkobs:ptrs-t2"
                                else if box /= 42
                                  then deny "thunkobs:box-value"
                                  else putStrLn "thunkobs:ok"

-- JVM-only admits (never run natively; all target-defined): THUNK
-- data-image layout -- two-word header, stable per-image ordinals,
-- reserved zero, zero ptr slots, exact full-word payload at the numeric
-- base, repeat stability, distinct ordinals across code sites -- and PAP
-- whereFrom -- flag, desc 25, ONE shared image echo plus shared
-- table_name/label pointers across two differently-sourced fun-values.
-- Expected payload words are pure functions of the opaque bodies above
-- (same derivation as the unpack-closure fixture). t2's two word lanes
-- are asserted as a set: capture order follows an implementation-keyed
-- sort the source cannot pin, so no lane order is asserted. t1's (1,1)
-- layout (size 32, one ptr slot holding zero at index 2, payload at
-- index 3) is pinned by the same trailing box-value guard as shared
-- (see the mkBox note). The jvm-diag vector is bound BEFORE the
-- predicate chain and every failure carries it, same as shared.
jvmAdmit :: IO ()
jvmAdmit = case opaqueI of
  I# i -> case opaqueW of
    W# w -> let box = mkBox opaqueB
                t1 = mkT1 i box
                t2 = mkT2 i w
                x = mkBox opaqueB
                pap1 = \a b -> addC a (addC b x)
                pap2 = \a b -> mulC a (mulC b x)
            in case unpackClosure# t1 of
              (# _, d1a, p1a #) -> case unpackClosure# t1 of
                (# _, d1b, _ #) -> case unpackClosure# t2 of
                  (# _, d2, p2 #) -> do
                    (g1, n1, e1, tn1, lb1) <- whereFromEntry pap1
                    (g2, n2, e2, tn2, lb2) <- whereFromEntry pap2
                    let o1a = w64 d1a 0#
                        o1b = w64 d1b 0#
                        o2 = w64 d2 0#
                        u2 = w64 d2 2#
                        v2 = w64 d2 3#
                        s1 = I# (sizeofByteArray# d1a)
                        s2 = I# (sizeofByteArray# d2)
                        q1 = I# (sizeofArray# p1a)
                        q2 = I# (sizeofArray# p2)
                        r1 = w64 d1a 1#
                        r2 = w64 d2 1#
                        ps = w64 d1a 2#
                        pl1 = w64 d1a 3#
                        diag = "thunkobs:jvm-diag"
                          ++ " s1=" ++ show s1 ++ " s2=" ++ show s2
                          ++ " q1=" ++ show q1 ++ " q2=" ++ show q2
                          ++ " o1a=" ++ show o1a ++ " o1b=" ++ show o1b
                          ++ " o2=" ++ show o2
                          ++ " r1=" ++ show r1 ++ " r2=" ++ show r2
                          ++ " ps=" ++ show ps ++ " pl1=" ++ show pl1
                          ++ " u2=" ++ show u2 ++ " v2=" ++ show v2
                          ++ " g1=" ++ show g1 ++ " n1=" ++ show n1
                          ++ " e1=" ++ show e1 ++ " tn1=" ++ show tn1
                          ++ " lb1=" ++ show lb1
                          ++ " g2=" ++ show g2 ++ " n2=" ++ show n2
                          ++ " e2=" ++ show e2 ++ " tn2=" ++ show tn2
                          ++ " lb2=" ++ show lb2
                          ++ " bx=" ++ show box
                        deny tag = error (tag ++ " " ++ diag)
                    if s1 /= 32
                      then deny "thunkobs:jvm-size-t1"
                      else if s2 /= 32
                        then deny "thunkobs:jvm-size-t2"
                        else if q1 /= 1
                          then deny "thunkobs:jvm-ptrs-t1"
                          else if q2 /= 0
                            then deny "thunkobs:jvm-ptrs-t2"
                            else if o1a == 0 || o2 == 0
                              then deny "thunkobs:jvm-ordinal-zero"
                              else if o1a /= o1b
                                then deny "thunkobs:jvm-ordinal-unstable"
                                else if o1a == o2
                                  then deny "thunkobs:jvm-ordinal-shared"
                                  else if r1 /= 0 || r2 /= 0
                                    then deny "thunkobs:jvm-reserved"
                                    else if ps /= 0
                                      then deny "thunkobs:jvm-ptr-slot"
                                      else if pl1 /= 17212176183586094827
                                        then deny "thunkobs:jvm-word-t1"
                                        else if (u2 /= 17212176183586094827 || v2 /= 18446744073709551615)
                                              && (u2 /= 18446744073709551615 || v2 /= 17212176183586094827)
                                          then deny "thunkobs:jvm-words-t2"
                                          else if g1 /= 1 || g2 /= 1
                                            then deny "thunkobs:jvm-pap-miss"
                                            else if n1 /= 25 || n2 /= 25
                                              then deny "thunkobs:jvm-pap-desc"
                                              else if e1 == 0 || e1 /= e2
                                                then deny "thunkobs:jvm-pap-image"
                                                else if tn1 == 0 || tn1 /= tn2
                                                  then deny "thunkobs:jvm-pap-table"
                                                  else if lb1 == 0 || lb1 /= lb2
                                                    then deny "thunkobs:jvm-pap-label"
                                                    else if box /= 42
                                                      then deny "thunkobs:jvm-box-value"
                                                      else putStrLn "thunkobs:jvm-admit-ok"

-- JVM-only refusal: unpacking the (never forced) CAF dies with the named
-- CAF diagnostic. Never run natively (native unpacks CAFs fine). The
-- fallback marker exists only to fail the run-admit check loudly if the
-- refusal ever stops firing.
jvmRefuseCaf :: IO ()
jvmRefuseCaf = case unpackClosure# caf of
  (# _, _, _ #) -> putStrLn "thunkobs:caf-admitted"

-- JVM-only refusal: unpacking a PAP (fun-value) dies with the named
-- fun-descriptor diagnostic. Never run natively (native unpacks PAPs
-- fine, including the fun pointer the JVM cannot honestly map).
jvmRefusePap :: IO ()
jvmRefusePap =
  let x = mkBox opaqueB
      pap = \a b -> addC a (addC b x)
  in case unpackClosure# pap of
    (# _, _, _ #) -> putStrLn "thunkobs:pap-unpack-admitted"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("jvm-admit" : _) -> jvmAdmit
    ("jvm-refuse-caf" : _) -> jvmRefuseCaf
    ("jvm-refuse-pap" : _) -> jvmRefusePap
    _ -> shared
