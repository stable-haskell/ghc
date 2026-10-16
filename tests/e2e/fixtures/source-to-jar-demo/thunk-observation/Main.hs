-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..), unIO)
import GHC.Internal.ClosureTypes (ClosureType (PAP))
import GHC.Internal.InfoProv.Types (InfoProv (..), getIPE, ipeProv, peekInfoProv)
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

-- Application-thunk producers. The bodies are never entered
-- (observation strictly precedes any forcing -- nothing in this program
-- ever forces an observed thunk), so only the argument shape matters.
-- t1/t2 below map to (1,1)/(0,2) THUNKs on both backends.
--
-- t1's pointer lane is a RUNTIME-FROZEN ByteArray# holding 42,
-- allocated by state-threaded primops inside shared/jvmAdmit just
-- before the observation lets (see below). ByteArray# is an unlifted
-- GC-traced pointer, so a thunk capturing it keeps it alive from the
-- pointer section: t1 = mkT1 i ba has payload {ba, i} = (1,1) with
-- native type 19, and unpackClosure# reports one pointer. Data
-- dependence on IO-produced state is what pins the shape at every
-- -O level: the allocation cannot float or fold (state-threaded
-- primops, value unknowable until runtime), the read inside mkT1's
-- body cannot resolve (a runtime array is not a constructor, so no
-- case-of-known-constructor), and floating the read itself out of
-- t1 would speculate an unlifted (strict) value out of a
-- never-entered thunk, which GHC does not do. Even if -O1 unfolds
-- mkT1's wrapper at the call site (measured -O1 behavior in both
-- STG dumps despite NOINLINE), the unfolded body is a primop read
-- on the local ba plus i, so ba stays captured and t1 stays (1,1).
-- The guard reads the array through w64 (indexWord64Array#), a
-- textually different primop from mkT1's indexWordArray#, so the
-- two reads cannot CSE into one.
--
-- History (why not a lifted Int box): phase 1 measured single-use
-- `box = mkBox opaqueB` collapsing into t1's body at both levels
-- (genuine (0,1)). The option-a correction added a second strict
-- use (`box /= 42`) to pin a sibling; native -O0 then PASSED 19
-- but native -O1 still measured (0,1) (d1=17, p1sz=0). Fresh -O1
-- STG (/tmp/obs-dump-20261016-corrected/stg-O1.txt) root-caused it:
-- -ffull-laziness floated the CLOSED box RHS (`mkBox opaqueB`
-- mentions no local) to top level (lines 318-322, `box = \u [] ...`
-- among the top-level binds), while t1 stays local (lines 373-378,
-- `t1 = \u [] case box of ...`). A top-level reference is static,
-- not payload, so t1's local free vars are {i} = (0,1) -- the
-- guard's strict demand made float-OUT profitable instead of
-- pinning a sibling (-O0 has no such float-out, hence the split).
-- Re-anchoring with `mkBox (I# i)` was rejected on STG grounds:
-- unfolding the wrapper would expose `case (I# i) of`, a manifest
-- constructor the simplifier resolves, making box trivial/duplicable
-- and risking the same (0,1). The frozen-array route has no such
-- path: there is no constructor to see through and no lifted
-- intermediate to float or duplicate.
{-# NOINLINE mkT1 #-}
mkT1 :: Int# -> ByteArray# -> Int
mkT1 i ba = case indexWordArray# ba 0# of w -> I# (i +# word2Int# w)

{-# NOINLINE mkT2 #-}
mkT2 :: Int# -> Word# -> Int
mkT2 i w = I# (i +# word2Int# w)

-- Lifted-box producer, now used ONLY for the PAP fun-value
-- environments (`x = mkBox opaqueB` in jvmAdmit/jvmRefusePap). t1 no
-- longer goes through a lifted box: the sibling-pin design (a local
-- `box` closure captured by t1, held in place by a trailing strict
-- guard) is RETIRED -- native -O1 measured it collapsing to (0,1)
-- via full-laziness float-out of the closed box RHS to top level
-- (fresh -O1 STG lines 318-322 vs 373-378; see the mkT1 note).
-- t1's pointer lane is the runtime-frozen array instead, pinned by
-- data dependence rather than demand. t1/t2 themselves are never
-- forced anywhere in this program, so no IND can arise from
-- observation.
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

-- Typed PAP provenance observation: the qualified where-from-hit
-- getIPE core (getIPE obj def $ \ent -> ... peekInfoProv (ipeProv
-- ent)), instantiated with the generic-PAP content check. The entry
-- is decoded and EVERY comparison is case-forced INSIDE getIPE's
-- continuation, while the 72-byte entry buffer is alive; no raw
-- pointer is dereferenced after its owner drops. Expected content is
-- the ONE fixed generic PAP entry (contract section 6;
-- WhereFromThunkPapCheck pap-hit legs): table_name "PAP" (ipName),
-- closure_desc 25 (ipDesc), label "PAP" (ipLabel), and empty
-- ty_desc/unit/module/src_file/src_span. Cross-query pointer
-- identity is NOT asserted: IpeOps.lookup makes private per-call
-- snapshot copies, so entry addresses differ across queries by
-- design (IpeOps.java:118-125). A miss yields the False default and
-- fails the admit (HIT required, matching g1/g2 == 1).
{-# NOINLINE papProvOk #-}
papProvOk :: a -> IO Bool
papProvOk p = getIPE p False $ \ent -> do
  prov <- peekInfoProv (ipeProv ent)
  case ipName prov == "PAP"
    && ipDesc prov == PAP
    && ipTyDesc prov == ""
    && ipLabel prov == "PAP"
    && ipUnitId prov == ""
    && ipMod prov == ""
    && ipSrcFile prov == ""
    && ipSrcSpan prov == "" of
    True -> pure True
    False -> pure False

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
-- observed values together in the stderr log. The one-word array is
-- allocated and frozen by explicit state-threaded primops (not an
-- `IO ByteArray#` bind, which would lean on levity-polymorphic bind;
-- this form typechecks everywhere); the observation program runs via
-- unIO under the frozen binder. The trailing box-value guard reads
-- the array through w64 and pins the payload VALUE (42) plus keeps
-- the array observably live after observation; t1's (1,1) SHAPE
-- itself is pinned by data dependence on the array (see the mkT1
-- note), not by demand. Neither the guard nor diag ever forces t1.
shared :: IO ()
shared = case opaqueI of
  I# i -> case opaqueW of
    W# w -> IO $ \s0 ->
      case newByteArray# 8# s0 of
        (# s1, mba #) -> case writeWordArray# mba 0# 42## s1 of
          s2 -> case unsafeFreezeByteArray# mba s2 of
            (# s3, ba #) ->
              let t1 = mkT1 i ba
                  t2 = mkT2 i w
              in unIO (do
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
                            ++ " bx=" ++ show (w64 ba 0#)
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
                                  else if w64 ba 0# /= 42
                                    then deny "thunkobs:box-value"
                                    else putStrLn "thunkobs:ok"
              ) s3

-- JVM-only admits (never run natively; all target-defined): THUNK
-- data-image layout -- two-word header, stable per-image ordinals,
-- reserved zero, zero ptr slots, exact full-word payload at the numeric
-- base, repeat stability, distinct ordinals across code sites -- and PAP
-- whereFrom -- flag, desc 25, ONE shared image echo plus per-PAP
-- typed generic-entry content (ipName/ipLabel "PAP", ipDesc 25,
-- other provenance fields empty), each forced inside getIPE.
-- Expected payload words are pure functions of the opaque bodies above
-- (same derivation as the unpack-closure fixture). t2's two word lanes
-- are asserted as a set: capture order follows an implementation-keyed
-- sort the source cannot pin, so no lane order is asserted. t1's (1,1)
-- layout (size 32, one ptr slot holding zero at index 2, payload at
-- index 3) comes from the same runtime-frozen array as shared (see
-- the mkT1 note); the trailing box-value guard pins the payload
-- value identically. The jvm-diag vector is bound BEFORE the
-- predicate chain and every failure carries it, same as shared.
jvmAdmit :: IO ()
jvmAdmit = case opaqueI of
  I# i -> case opaqueW of
    W# w -> IO $ \s0 ->
      case newByteArray# 8# s0 of
        (# s1, mba #) -> case writeWordArray# mba 0# 42## s1 of
          s2 -> case unsafeFreezeByteArray# mba s2 of
            (# s3, ba #) ->
              let t1 = mkT1 i ba
                  t2 = mkT2 i w
                  x = mkBox opaqueB
                  pap1 = \a b -> addC a (addC b x)
                  pap2 = \a b -> mulC a (mulC b x)
              in unIO (case unpackClosure# t1 of
                (# _, d1a, p1a #) -> case unpackClosure# t1 of
                  (# _, d1b, _ #) -> case unpackClosure# t2 of
                    (# _, d2, p2 #) -> do
                      (g1, n1, e1, tn1, lb1) <- whereFromEntry pap1
                      (g2, n2, e2, tn2, lb2) <- whereFromEntry pap2
                      c1 <- papProvOk pap1
                      c2 <- papProvOk pap2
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
                            ++ " bx=" ++ show (w64 ba 0#)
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
                                                  -- Typed generic-entry CONTENT for pap1 (c1, forced
                                                  -- inside getIPE): table_name "PAP", desc 25,
                                                  -- label "PAP", other fields empty. Pointer
                                                  -- identity across queries is NOT asserted
                                                  -- (per-call snapshot copies differ by design).
                                                  else if not c1
                                                    then deny "thunkobs:jvm-pap-table"
                                                    -- Same typed content for pap2 (c2); tag kept.
                                                    else if not c2
                                                      then deny "thunkobs:jvm-pap-label"
                                                      else if w64 ba 0# /= 42
                                                        then deny "thunkobs:jvm-box-value"
                                                        else putStrLn "thunkobs:jvm-admit-ok"
              ) s3

-- JVM-only refusal: unpacking the (never forced) CAF dies with the named
-- CAF diagnostic. Never run natively (native unpacks CAFs fine). The
-- fallback marker exists only to fail the run-admit check loudly if the
-- refusal ever stops firing.
--
-- Geometry demand (phase-5 DCE fix): the returned array geometry is
-- forced into the fallback output, so the observation cannot be
-- dead-code-eliminated -- both sizes are runtime values GHC cannot
-- fold (same primop surface as the admit legs). Case-forcing faults
-- before any print on the expected path; on an admit-bug path it
-- prints marker + geometry (rc 0 then fails assertNotEqual honestly).
jvmRefuseCaf :: IO ()
jvmRefuseCaf = case unpackClosure# caf of
  (# _, d, p #) -> case I# (sizeofByteArray# d) of
    s1 -> case I# (sizeofArray# p) of
      q1 -> putStrLn ("thunkobs:caf-admitted " ++ show s1 ++ " " ++ show q1)

-- JVM-only refusal: unpacking a PAP (fun-value) dies with the named
-- fun-descriptor diagnostic. Never run natively (native unpacks PAPs
-- fine, including the fun pointer the JVM cannot honestly map).
-- Same geometry-demand fix as jvmRefuseCaf (phase 5): without it GHC
-- DCEs the observation and the leg prints the constant fallback.
jvmRefusePap :: IO ()
jvmRefusePap =
  let x = mkBox opaqueB
      pap = \a b -> addC a (addC b x)
  in case unpackClosure# pap of
    (# _, d, p #) -> case I# (sizeofByteArray# d) of
      s1 -> case I# (sizeofArray# p) of
        q1 -> putStrLn ("thunkobs:pap-unpack-admitted " ++ show s1 ++ " " ++ show q1)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("jvm-admit" : _) -> jvmAdmit
    ("jvm-refuse-caf" : _) -> jvmRefuseCaf
    ("jvm-refuse-pap" : _) -> jvmRefusePap
    _ -> shared
