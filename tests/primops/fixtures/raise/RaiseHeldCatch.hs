-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | HELD typed-catch discipline for the raise trio (Goal 0024 P4, C4 §7):
-- mirrors @TagEnumTypedCatch.hs@ (ER-7). No handler types the payload as
-- @ArithException@. The payload is the disclosed CP-2 C0 placeholder, so
-- handlers observe it only without matching -- polymorphically with @seq@
-- (WHNF-observable) or ascribed @SomeException@ but argument-ignoring
-- (likewise, as native on the literal path) -- and each entry answers 7.
-- A matching handler still faults; typed matching stays open until CP-2
-- retirement. XU-D5 owed. NO typed-catch claims.
module RaiseHeldCatch
  ( catchPolyUnderflow
  , catchPolyOverflow
  , catchPolyDivZero
  , catchSomeDivZero
  ) where

import GHC.Exts
import GHC.Internal.Exception (SomeException)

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

{-# NOINLINE polyHandler #-}
polyHandler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
polyHandler e s = case e `seq` I# 7# of
  I# n -> (# s, I# n #)

{-# NOINLINE someHandler #-}
someHandler :: SomeException -> State# RealWorld -> (# State# RealWorld, Int #)
someHandler _e s = (# s, I# 7# #)

-- | Polymorphic @seq@-only handler over @raiseUnderflow#@: answers 7.
catchPolyUnderflow :: Int# -> Int#
catchPolyUnderflow n =
  case runRW# (\s -> catch# (\s0 -> bodyUnderflow n s0) polyHandler s) of
    (# _, I# r #) -> r

-- | Polymorphic @seq@-only handler over @raiseOverflow#@: answers 7.
catchPolyOverflow :: Int# -> Int#
catchPolyOverflow n =
  case runRW# (\s -> catch# (\s0 -> bodyOverflow n s0) polyHandler s) of
    (# _, I# r #) -> r

-- | Polymorphic @seq@-only handler over @raiseDivZero#@: answers 7.
catchPolyDivZero :: Int# -> Int#
catchPolyDivZero n =
  case runRW# (\s -> catch# (\s0 -> bodyDivZero n s0) polyHandler s) of
    (# _, I# r #) -> r

-- | @SomeException@-ascribed but argument-ignoring handler over
-- @raiseDivZero#@: answers 7 with no fault, as native on the literal
-- path. (Typed elimination of the payload is HELD (XU-D5): no
-- unconditional fault is asserted. Only argument-ignoring handlers,
-- polymorphic @seq@ observation, and top-handler rendering are pinned.)
catchSomeDivZero :: Int# -> Int#
catchSomeDivZero n =
  case runRW# (\s -> catch# (\s0 -> bodyDivZero n s0) someHandler s) of
    (# _, I# r #) -> r
