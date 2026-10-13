-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Goal 0024 P5 slice: @clearCCS#@ in the supported nonprofiling
-- profile. Pinned semantics: transparent apply (@clearCCS# m s ≡ m s@).
-- The action is entered, its single lifted result delivered unchanged,
-- its exceptions\/divergence\/blocking propagated unchanged; no CCS
-- state is read or written (none exists). Profiling JSTG never reaches
-- this lowering (upstream @ccs "singleton" refusal).
module CcsClearSlice (probeClear, clearInt, clearIntOf) where

import GHC.Exts (Int (I#), RealWorld, State#)
import GHC.Prim (clearCCS#)

-- | Raw primop call: enter @m@ transparently.
{-# NOINLINE probeClear #-}
probeClear :: (State# RealWorld -> (# State# RealWorld, a #))
  -> State# RealWorld -> (# State# RealWorld, a #)
probeClear m s = clearCCS# m s

-- | @42@ through the transparent edge (value identity).
{-# NOINLINE clearInt #-}
clearInt :: State# RealWorld -> (# State# RealWorld, Int #)
clearInt s = probeClear (\s' -> (# s', I# 42# #)) s

-- | Apply the edge to a caller-supplied action (differential hook).
{-# NOINLINE clearIntOf #-}
clearIntOf :: (State# RealWorld -> (# State# RealWorld, Int #))
  -> State# RealWorld -> (# State# RealWorld, Int #)
clearIntOf m s = probeClear m s
