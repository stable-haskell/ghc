-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | catch# over literal out-of-range tags (5# and -1#) with a handler that
-- seqs the exception and returns 7# (CatchStmEmpty precedent: the handler
-- never inspects the payload, so the placeholder agrees with native). The
-- tagToEnum# result is forced as a VALUE through the opaque `use` (a case
-- scrutinee would compile to tag tests with a silent default instead of
-- throwing): native folds both literals to the catchable ErrorCall at -O0
-- and -O1 (measured on the pinned oracle); the JVM raises the catchable
-- tagToEnumOutOfRange placeholder. Expected value: 7 + 7 = 14.
module TagEnumCatch (entry) where

import GHC.Exts

{-# NOINLINE use #-}
use :: Bool -> Int#
use b = case b of
  True -> 1#
  False -> 0#

-- The literals sit AT the sites: the tagToEnum# constant rule only fires on
-- a syntactic literal (through a parameter it would stay a runtime index).
body5 :: State# RealWorld -> (# State# RealWorld, Int #)
body5 s = case use (tagToEnum# 5#) of
  n -> (# s, I# n #)
{-# NOINLINE body5 #-}

bodyNeg :: State# RealWorld -> (# State# RealWorld, Int #)
bodyNeg s = case use (tagToEnum# (-1#)) of
  n -> (# s, I# n #)
{-# NOINLINE bodyNeg #-}

-- seq stays in STG. A null or non-closure payload faults instead of returning 7.
handler :: a -> State# RealWorld -> (# State# RealWorld, Int #)
handler e s = case e `seq` I# 7# of
  I# n -> (# s, I# n #)
{-# NOINLINE handler #-}

entry :: Int# -> Int#
entry _ = case runRW# (\s -> catch# (\s0 -> body5 s0) handler s) of
  (# _, I# r1 #) -> case runRW# (\s -> catch# (\s0 -> bodyNeg s0) handler s) of
    (# _, I# r2 #) -> r1 +# r2
