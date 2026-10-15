-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native scalar-model driver for the standalone 128-bit probe.
--
-- Prints the same 17-selector rows the probe consumer sweeps from
-- 'VecFmaMinMaxProbe128Slice.probeEntry', but from the independent scalar
-- 'VecFmaMinMaxProbe128Model.modelProbeEntry': lane-at-a-time scalar
-- fmaddFloat# per FMA lane and comparison-selected lanes per min lane
-- (signed order for Int32), over the same frozen probe case table (shared
-- by construction: one case table emits both the Slice and the Model) and
-- the identical index-weighted observation fold. The model binary needs no
-- vector primop support (scalar execution path only); that independence is
-- the point of this leg, so this driver imports the Model alone and never
-- the Slice.
--
-- Observation policy (frozen, quoted from the Slice): obs 0 is an
-- index-weighted wrapping Word sum over result-lane raw bits with NaN lanes
-- mapped to the canonical NaN (exact comparison); obs 1 (float only) is the
-- NaN lane count (classification-only). Integer lanes observe obs 0 only.
-- Signed zeros are exact. MINMAX-FP-001 is held (no FP min/max worker).
--
-- Rows are @"n value"@ for selectors @0..16@: cases @0..15@ are the frozen
-- probe corpus (fmaddFloatX4 c 0..5 x obs 0..1 = 12 rows, minInt32X4 c 0..3
-- = 4 rows) and row 16 is the committed default-arm probe (@-1#@).
-- This probe qualifies its selected rows ONLY: not the 601-row corpus, not
-- all 84 names, and not a native-vector differential (HELD).
--
-- Capture (flags must match any slice-native leg invocation):
--
-- > ghc --make -O1 -itests/primops/fixtures/vecfmaminmax \
-- >   VecFmaMinMaxProbe128ModelMain.hs -o vecprobe128-model-probe
--
-- Case indices are frozen by @probeCaseCount = 16@.
module Main where

import GHC.Exts (Int (I#))
import VecFmaMinMaxProbe128Model (modelProbeEntry)

main :: IO ()
main = mapM_ observe [0 .. 16]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (modelProbeEntry i)))
