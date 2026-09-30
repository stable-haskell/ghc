-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | Execution fixture for test_tagtoenum_typed_catch: three entries sharing
-- one export. Every tagToEnum# site takes an opaque (NOINLINE, arg-derived)
-- tag so the site survives at -O0 and -O1 (the test refuses to run vacuous).
-- Unlike TagEnumExec's seq-only handler, these handlers match the raised
-- value directly against the bare ErrorCall constructor (non-native shape
-- step: native GHC raises a SomeException wrapping ErrorCall) and observe
-- its String field, which only the rooted interim graph satisfies. TC-R2
-- and Goal 0026 AC4 stay open.
module TagEnumTypedCatch (catchFirst, catchLen, catchSum) where

import GHC.Exts
import GHC.Internal.Exception (ErrorCall(..))

data Trio = T0 | T1 | T2

{-# NOINLINE oorTag #-}
oorTag :: Int# -> Int#
oorTag n = case n of
  0# -> 5#
  _ -> 5#

num :: Trio -> Int#
num t = case t of
  T0 -> 0#
  T1 -> 1#
  T2 -> 2#
{-# NOINLINE num #-}

firstChar :: [Char] -> Int#
firstChar s = case s of
  [] -> 0#
  (C# c : _) -> ord# c
{-# NOINLINE firstChar #-}

msgLen :: [Char] -> Int#
msgLen s = case s of
  [] -> 0#
  (_ : rest) -> 1# +# msgLen rest
{-# NOINLINE msgLen #-}

msgSum :: [Char] -> Int#
msgSum s = case s of
  [] -> 0#
  (C# c : rest) -> ord# c +# msgSum rest
{-# NOINLINE msgSum #-}

body :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
body t s = case num (tagToEnum# t) of
  r -> (# s, I# r #)
{-# NOINLINE body #-}

typedFirst :: ErrorCall -> State# RealWorld -> (# State# RealWorld, Int #)
typedFirst e s = case e of
  ErrorCall msg -> case firstChar msg of r -> (# s, I# r #)
{-# NOINLINE typedFirst #-}

typedLen :: ErrorCall -> State# RealWorld -> (# State# RealWorld, Int #)
typedLen e s = case e of
  ErrorCall msg -> case msgLen msg of r -> (# s, I# r #)
{-# NOINLINE typedLen #-}

typedSum :: ErrorCall -> State# RealWorld -> (# State# RealWorld, Int #)
typedSum e s = case e of
  ErrorCall msg -> case msgSum msg of r -> (# s, I# r #)
{-# NOINLINE typedSum #-}

-- | catch# over a COMPUTED out-of-range tag with a TYPED handler: the
-- ord# of the ErrorCall message's first character (116 = 't').
catchFirst :: Int# -> Int#
catchFirst n = case runRW# (\s -> catch# (\s0 -> body (oorTag n) s0) typedFirst s) of
  (# _, I# r #) -> r

-- | catch# over a COMPUTED out-of-range tag with a TYPED handler: the
-- length of the ErrorCall message (32).
catchLen :: Int# -> Int#
catchLen n = case runRW# (\s -> catch# (\s0 -> body (oorTag n) s0) typedLen s) of
  (# _, I# r #) -> r

-- | catch# over a COMPUTED out-of-range tag with a TYPED handler: the sum
-- of the ErrorCall message codepoints (3019).
catchSum :: Int# -> Int#
catchSum n = case runRW# (\s -> catch# (\s0 -> body (oorTag n) s0) typedSum s) of
  (# _, I# r #) -> r
