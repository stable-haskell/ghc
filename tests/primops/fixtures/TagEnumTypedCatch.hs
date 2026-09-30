-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | Execution fixture for test_tagtoenum_typed_catch: three entries sharing
-- one export. Every tagToEnum# site takes an opaque (NOINLINE, arg-derived)
-- tag so the site survives at -O0 and -O1 (the test refuses to run vacuous).
-- Re-scoped (ER-7): no handler types the payload as ErrorCall. The payload
-- is the disclosed CP-2 C0 placeholder, so handlers observe it only without
-- matching -- polymorphically with seq (WHNF-observable) or ascribed
-- SomeException but argument-ignoring (likewise, as native on the literal
-- path) -- and each entry answers 7. A matching handler still faults; typed
-- matching stays open until CP-2 retirement. TC-R2 and Goal 0026 AC4 stay
-- open.
module TagEnumTypedCatch (catchPoly, catchSome, catchNeg) where

import GHC.Exts
import GHC.Internal.Exception (SomeException)

data Trio = T0 | T1 | T2

{-# NOINLINE oorTag #-}
oorTag :: Int# -> Int#
oorTag n = case n of
  0# -> 5#
  _ -> 5#

{-# NOINLINE oorNegTag #-}
oorNegTag :: Int# -> Int#
oorNegTag n = case n of
  0# -> -1#
  _ -> -1#

num :: Trio -> Int#
num t = case t of
  T0 -> 0#
  T1 -> 1#
  T2 -> 2#
{-# NOINLINE num #-}

body :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
body t s = case num (tagToEnum# t) of
  r -> (# s, I# r #)
{-# NOINLINE body #-}

polyHandler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
polyHandler e s = case e `seq` I# 7# of
  I# n -> (# s, I# n #)
{-# NOINLINE polyHandler #-}

someHandler :: SomeException -> State# RealWorld -> (# State# RealWorld, Int #)
someHandler _e s = (# s, I# 7# #)
{-# NOINLINE someHandler #-}

-- | catch# over a COMPUTED out-of-range tag with a polymorphic seq-only
-- handler: the placeholder is WHNF-observable, so this answers 7.
catchPoly :: Int# -> Int#
catchPoly n = case runRW# (\s -> catch# (\s0 -> body (oorTag n) s0) polyHandler s) of
  (# _, I# r #) -> r

-- | catch# over a COMPUTED out-of-range tag with a SomeException-ascribed
-- but argument-ignoring handler: answers 7 with no fault, as native on
-- the literal path. (A seq-ing SomeException handler still faults: GHC
-- specializes typed seq to a constructor match.)
catchSome :: Int# -> Int#
catchSome n = case runRW# (\s -> catch# (\s0 -> body (oorTag n) s0) someHandler s) of
  (# _, I# r #) -> r

-- | catch# over a COMPUTED negative out-of-range tag with the polymorphic
-- seq-only handler: the lower bound (0 <= t) raises too, answered 7.
catchNeg :: Int# -> Int#
catchNeg n = case runRW# (\s -> catch# (\s0 -> body (oorNegTag n) s0) polyHandler s) of
  (# _, I# r #) -> r
