-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module KillThreadEntry (killThreadEntry) where

import Control.Exception (SomeException)
import GHC.Exts (Int#, RealWorld, State#, ThreadId#, killThread#, (+#))

-- Keep the five logical arguments visible at the post-unarisation boundary:
-- ThreadId#, lifted exception, live lifted reference, Int#, and State#.
-- The non-tail result forces the reference and word through killThread#'s
-- synchronous delivery/continuation path.
{-# NOINLINE killThreadEntry #-}
killThreadEntry
  :: ThreadId#
  -> SomeException
  -> live
  -> Int#
  -> State# RealWorld
  -> (# State# RealWorld, live, Int# #)
killThreadEntry tid exception live value state0 =
  case killThread# tid exception state0 of
    state1 -> (# state1, live, value +# 7# #)
