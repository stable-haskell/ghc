-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedDatatypes #-}
module StablePtrEntry (entry) where

import GHC.Exts

-- Coordinator-owned JVM-leg closed entries for the S1 stableptr trio
-- (Root shipped Main-only observables; --io Main cannot link yet).
-- Arms replicate the Main observables (100/1/0) through Int#-valued
-- entries: unforced lazy CAF + unlifted U round-trip (arm 0),
-- same-pointer equality (arm 1), separate-allocation inequality
-- (arm 2). realWorld# state threading (CcsClearExec precedent):
-- runRW# floats out-of-program under case arms here, and `error`
-- is out-of-program, so the crash-on-entry property stays with
-- Root's Main (proven natively) + StablePtrCheck runtime
-- (UNEVALUATED state pin). The CAF keeps a genuine heap-thunk
-- payload on the JVM leg.

type U :: UnliftedType
data U = U Int# Int#

{-# NOINLINE lazyPayload #-}
lazyPayload :: Int
lazyPayload = I# 42#

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> case makeStablePtr# lazyPayload realWorld# of
    (# s1, _ #) ->
      case makeStablePtr# (U 97# 3#) s1 of
        (# s2, q #) ->
          case deRefStablePtr# q s2 of
            (# _, U a b #) -> a +# b
  1# -> case makeStablePtr# (U 1# 2#) realWorld# of
    (# _, p #) -> eqStablePtr# p p
  -- Wildcard duplicates arm 2 (ArrayViewExec precedent): an incomplete
  -- case pulls patError, an out-of-program call the JVM leg refuses.
  _ -> case makeStablePtr# (U 1# 2#) realWorld# of
    (# s1, p #) ->
      case makeStablePtr# (U 1# 2#) s1 of
        (# _, q #) -> eqStablePtr# p q
