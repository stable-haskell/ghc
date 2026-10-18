-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Goal 0029 FpCompare native/JVM acceptance source (source-UNRUN: capture
-- and run with the ordinary pinned native and generated-JAR paths once the
-- comparison seam is wired; this file stores no oracle). Each NOINLINE
-- worker is one direct Float#/Double# comparison primop applied to its
-- two formals. Probes drive the workers from raw bit patterns so NaN in
-- either position, signed zeros, infinities, denormals and normals are
-- all observed; only the 0/1 Int# outcome is printed, never payload
-- bits, so signaling-NaN probes observe unordered outcomes only (no
-- signaling-NaN payload claim, per ADR 0028). Preserve native stdout as
-- the independent oracle; differences remain explicit failures or
-- unsupported cases pending a compatibility decision, never
-- normalization.
module Main (main) where

import GHC.Exts

{-# NOINLINE cmpLtF32 #-}
cmpLtF32 :: Float# -> Float# -> Int#
cmpLtF32 x# y# = ltFloat# x# y#

{-# NOINLINE cmpLeF32 #-}
cmpLeF32 :: Float# -> Float# -> Int#
cmpLeF32 x# y# = leFloat# x# y#

{-# NOINLINE cmpEqF32 #-}
cmpEqF32 :: Float# -> Float# -> Int#
cmpEqF32 x# y# = eqFloat# x# y#

{-# NOINLINE cmpNeF32 #-}
cmpNeF32 :: Float# -> Float# -> Int#
cmpNeF32 x# y# = neFloat# x# y#

{-# NOINLINE cmpGeF32 #-}
cmpGeF32 :: Float# -> Float# -> Int#
cmpGeF32 x# y# = geFloat# x# y#

{-# NOINLINE cmpGtF32 #-}
cmpGtF32 :: Float# -> Float# -> Int#
cmpGtF32 x# y# = gtFloat# x# y#

{-# NOINLINE cmpF32 #-}
cmpF32 :: (Float# -> Float# -> Int#) -> Word# -> Word# -> Int#
cmpF32 op x# y# = op
  (castWord32ToFloat# (wordToWord32# x#))
  (castWord32ToFloat# (wordToWord32# y#))

-- (left bits, right bits): NaN in each position, NaN vs NaN,
-- signaling-NaN vs normal (outcome only), signed zeros both orders,
-- infinities, denormal/normal boundaries, normals both orders, equal.
probes32 :: [(Word#, Word#)]
probes32 =
  [ (0x7fc12345##, 0x3f800000##) -- quiet NaN vs 1.0
  , (0x3f800000##, 0x7fc12345##) -- 1.0 vs quiet NaN
  , (0x7fc12345##, 0x7ff67890##) -- NaN vs NaN, distinct payloads
  , (0x7f812345##, 0x3f800000##) -- signaling NaN vs 1.0, outcome only
  , (0x00000000##, 0x80000000##) -- +0 vs -0
  , (0x80000000##, 0x00000000##) -- -0 vs +0
  , (0x7f800000##, 0xff800000##) -- +inf vs -inf
  , (0x7f800000##, 0x7f7fffff##) -- +inf vs max normal
  , (0xff800000##, 0xff7fffff##) -- -inf vs min normal
  , (0x00000001##, 0x3f800000##) -- min denormal vs 1.0
  , (0x007fffff##, 0x00800000##) -- max denormal vs min normal
  , (0x3f800000##, 0x40000000##) -- 1.0 vs 2.0
  , (0x40000000##, 0x3f800000##) -- 2.0 vs 1.0
  , (0x40490fdb##, 0x40490fdb##) -- equal normals
  ]

{-# NOINLINE cmpLtF64 #-}
cmpLtF64 :: Double# -> Double# -> Int#
cmpLtF64 x# y# = x# <## y#

{-# NOINLINE cmpLeF64 #-}
cmpLeF64 :: Double# -> Double# -> Int#
cmpLeF64 x# y# = x# <=## y#

{-# NOINLINE cmpEqF64 #-}
cmpEqF64 :: Double# -> Double# -> Int#
cmpEqF64 x# y# = x# ==## y#

{-# NOINLINE cmpNeF64 #-}
cmpNeF64 :: Double# -> Double# -> Int#
cmpNeF64 x# y# = x# /=## y#

{-# NOINLINE cmpGeF64 #-}
cmpGeF64 :: Double# -> Double# -> Int#
cmpGeF64 x# y# = x# >=## y#

{-# NOINLINE cmpGtF64 #-}
cmpGtF64 :: Double# -> Double# -> Int#
cmpGtF64 x# y# = x# >## y#

{-# NOINLINE cmpF64 #-}
cmpF64 :: (Double# -> Double# -> Int#) -> Word# -> Word# -> Int#
cmpF64 op x# y# = op
  (castWord64ToDouble# (wordToWord64# x#))
  (castWord64ToDouble# (wordToWord64# y#))

probes64 :: [(Word#, Word#)]
probes64 =
  [ (0x7ff8000000000001##, 0x3ff0000000000000##) -- quiet NaN vs 1.0
  , (0x3ff0000000000000##, 0x7ff8000000000001##) -- 1.0 vs quiet NaN
  , (0x7ff8000000000001##, 0x7ff4000000000000##) -- NaN vs NaN, distinct payloads
  , (0x7ff0000000000001##, 0x3ff0000000000000##) -- signaling NaN vs 1.0, outcome only
  , (0x0000000000000000##, 0x8000000000000000##) -- +0 vs -0
  , (0x8000000000000000##, 0x0000000000000000##) -- -0 vs +0
  , (0x7ff0000000000000##, 0xfff0000000000000##) -- +inf vs -inf
  , (0x7ff0000000000000##, 0x7fefffffffffffff##) -- +inf vs max normal
  , (0xfff0000000000000##, 0xffefffffffffffff##) -- -inf vs min normal
  , (0x0000000000000001##, 0x3ff0000000000000##) -- min denormal vs 1.0
  , (0x000fffffffffffff##, 0x0010000000000000##) -- max denormal vs min normal
  , (0x3ff0000000000000##, 0x4000000000000000##) -- 1.0 vs 2.0
  , (0x4000000000000000##, 0x3ff0000000000000##) -- 2.0 vs 1.0
  , (0x400921fb54442d18##, 0x400921fb54442d18##) -- equal normals
  ]

main :: IO ()
main = do
  mapM_ (print . I# . uncurry (cmpF32 cmpLtF32)) probes32
  mapM_ (print . I# . uncurry (cmpF32 cmpLeF32)) probes32
  mapM_ (print . I# . uncurry (cmpF32 cmpEqF32)) probes32
  mapM_ (print . I# . uncurry (cmpF32 cmpNeF32)) probes32
  mapM_ (print . I# . uncurry (cmpF32 cmpGeF32)) probes32
  mapM_ (print . I# . uncurry (cmpF32 cmpGtF32)) probes32
  mapM_ (print . I# . uncurry (cmpF64 cmpLtF64)) probes64
  mapM_ (print . I# . uncurry (cmpF64 cmpLeF64)) probes64
  mapM_ (print . I# . uncurry (cmpF64 cmpEqF64)) probes64
  mapM_ (print . I# . uncurry (cmpF64 cmpNeF64)) probes64
  mapM_ (print . I# . uncurry (cmpF64 cmpGeF64)) probes64
  mapM_ (print . I# . uncurry (cmpF64 cmpGtF64)) probes64
