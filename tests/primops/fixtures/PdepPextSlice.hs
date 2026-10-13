-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module PdepPextSlice where

import GHC.Exts

-- Word# wrappers use the launcher's word-lane protocol. The pdep#/pext#
-- primops stay visible with -O1; inputs arrive at runtime, not as literals.
-- Argument order is (src, mask), matching GHC's BMI2 deposit/extract.
{-# NOINLINE deposit #-}
deposit :: Word# -> Word# -> Word#
deposit src mask = pdep# src mask

{-# NOINLINE extract #-}
extract :: Word# -> Word# -> Word#
extract src mask = pext# src mask
