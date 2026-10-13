-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | Execution fixture for the raise trio (Goal 0024 P4, C4): six entries
-- sharing one export. Every trio site takes the unboxed unit @void#@ (the
-- frontend exports it as @void#@; STG keeps the single void arg per
-- Unarise) and never returns (control-effect, @botDiv@ imprecise like
-- @raise#@). Sites are kept opaque via NOINLINE + arg-derived dispatch so
-- they survive at -O0 and -O1 (tests refuse to run vacuous).
--
-- Caught entries (handler runs, @seq@ observes WHNF, answers 7) mirror
-- @TagEnumExec.catchOor@; uncaught entries exit 1 with the PINNED Show
-- text on stderr (coordinator verifies byte-equality differentially vs
-- the pinned oracle). NO typed-catch claims: typed @ArithException@
-- matching is HELD for XU-D5 (see @RaiseHeldCatch.hs@).
module RaiseExec
  ( catchUnderflow
  , catchOverflow
  , catchDivZero
  , uncaughtUnderflow
  , uncaughtOverflow
  , uncaughtDivZero
  ) where

import GHC.Exts

{-# NOINLINE pickUnderflow #-}
pickUnderflow :: Int# -> Int#
pickUnderflow n = case n of
  0# -> raiseUnderflow# void#
  _ -> raiseUnderflow# void#

{-# NOINLINE pickOverflow #-}
pickOverflow :: Int# -> Int#
pickOverflow n = case n of
  0# -> raiseOverflow# void#
  _ -> raiseOverflow# void#

{-# NOINLINE pickDivZero #-}
pickDivZero :: Int# -> Int#
pickDivZero n = case n of
  0# -> raiseDivZero# void#
  _ -> raiseDivZero# void#

{-# NOINLINE bodyUnderflow #-}
bodyUnderflow :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
bodyUnderflow n s = case pickUnderflow n of
  r -> (# s, I# r #)

{-# NOINLINE bodyOverflow #-}
bodyOverflow :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
bodyOverflow n s = case pickOverflow n of
  r -> (# s, I# r #)

{-# NOINLINE bodyDivZero #-}
bodyDivZero :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
bodyDivZero n s = case pickDivZero n of
  r -> (# s, I# r #)

{-# NOINLINE handler #-}
handler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
handler e s = case e `seq` I# 7# of
  I# n -> (# s, I# n #)

-- | @catch#@ over a COMPUTED @raiseUnderflow#@ site: the lowering always
-- raises the @underflow()@ placeholder, the @seq@-only handler always
-- answers 7 (WHNF-observable, no match).
catchUnderflow :: Int# -> Int#
catchUnderflow n =
  case runRW# (\s -> catch# (\s0 -> bodyUnderflow n s0) handler s) of
    (# _, I# r #) -> r

-- | @catch#@ over a COMPUTED @raiseOverflow#@ site: answers 7.
catchOverflow :: Int# -> Int#
catchOverflow n =
  case runRW# (\s -> catch# (\s0 -> bodyOverflow n s0) handler s) of
    (# _, I# r #) -> r

-- | @catch#@ over a COMPUTED @raiseDivZero#@ site: answers 7.
catchDivZero :: Int# -> Int#
catchDivZero n =
  case runRW# (\s -> catch# (\s0 -> bodyDivZero n s0) handler s) of
    (# _, I# r #) -> r

-- | Uncaught @raiseUnderflow#@: exit 1 with PINNED "arithmetic underflow".
uncaughtUnderflow :: Int# -> Int#
uncaughtUnderflow n = pickUnderflow n

-- | Uncaught @raiseOverflow#@: exit 1 with PINNED "arithmetic overflow".
uncaughtOverflow :: Int# -> Int#
uncaughtOverflow n = pickOverflow n

-- | Uncaught @raiseDivZero#@: exit 1 with PINNED "divide by zero".
uncaughtDivZero :: Int# -> Int#
uncaughtDivZero n = pickDivZero n
