-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native scalar-model driver for the SIMD FMA + min/max corpus (sources
-- only, coordinator runs the GHC/native legs).
--
-- Prints the same 600-selector rows the coordinator's slice-native leg
-- captures from 'VecFmaMinMaxSlice.entry', but from the independent
-- scalar 'VecFmaMinMaxModel.modelEntry': lane-at-a-time scalar
-- fmadd/fmsub/fnmadd/fnmsub primops per FMA lane and
-- comparison-selected lanes per min/max lane (signed order for Int,
-- unsigned for Word, MINMAX-FP-001 for Float/Double), over the same
-- frozen case table (shared by construction: one case table emits both
-- the Slice and the Model) and the identical index-weighted
-- observation fold. The coordinator differential model-vs-native-slice
-- validates the model against GHC itself. The model binary needs no
-- vector primop support (scalar execution path only); that independence
-- is the point of this leg, so this driver imports the Model alone and
-- never the Slice.
--
-- Observation policy (frozen before capture, quoted from the Slice):
-- obs 0 is an index-weighted wrapping Word sum over result-lane raw
-- bits with NaN lanes mapped to the canonical NaN (exact comparison);
-- obs 1 (float shapes only) is the NaN lane count
-- (classification-only: payload/sign unconstrained). Integer lanes
-- observe obs 0 only. The pinned testsuite notes float vector min/max
-- are backend-undefined for signed-zero/NaN inputs, so FP min/max
-- zero/NaN rows compare the frozen MINMAX-FP-001 rule against native
-- as a target-defined leg: divergence there is recorded, not a
-- failure. Nothing here weakens that classification.
--
-- Rows are @"n value"@ for selectors @0..600@: cases @0..599@ are the
-- frozen 'VecFmaMinMaxModel.caseCount' corpus (24 FMA workers x 12,
-- 48 integer min/max workers x 4, 12 FP min/max workers x 10) and row
-- 600 is the committed default-arm probe (committed Slice/Model
-- default: @-1#@).
--
-- Capture (coordinator-owned; flags must match the slice-native leg
-- invocation):
--
-- > ghc --make -O1 -mfma -itests/primops/fixtures/vecfmaminmax \
-- >   VecFmaMinMaxModelMain.hs -o vecfmaminmax-model-probe
--
-- Case indices are frozen by @VecFmaMinMaxModel.caseCount = 600@.
module Main where

import GHC.Exts (Int (I#))
import VecFmaMinMaxModel (modelEntry)

main :: IO ()
main = mapM_ observe [0 .. 600]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (modelEntry i)))
