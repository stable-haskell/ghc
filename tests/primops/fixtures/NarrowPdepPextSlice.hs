-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module NarrowPdepPextSlice where

import GHC.Exts

-- Narrow Word# deposit/extract use the launcher's word-lane protocol. The
-- pdep8#/16#/32# and pext8#/16#/32# primops stay visible with -O1; inputs
-- arrive at runtime, not as literals. Argument order is (src, mask),
-- matching GHC's BMI2 narrow deposit/extract. Results are confined to the
-- low 8/16/32 bits (upper bits zero); mask/src bits at or above the width
-- are ignored.
{-# NOINLINE deposit8 #-}
deposit8 :: Word# -> Word# -> Word#
deposit8 src mask = pdep8# src mask

{-# NOINLINE deposit16 #-}
deposit16 :: Word# -> Word# -> Word#
deposit16 src mask = pdep16# src mask

{-# NOINLINE deposit32 #-}
deposit32 :: Word# -> Word# -> Word#
deposit32 src mask = pdep32# src mask

{-# NOINLINE extract8 #-}
extract8 :: Word# -> Word# -> Word#
extract8 src mask = pext8# src mask

{-# NOINLINE extract16 #-}
extract16 :: Word# -> Word# -> Word#
extract16 src mask = pext16# src mask

{-# NOINLINE extract32 #-}
extract32 :: Word# -> Word# -> Word#
extract32 src mask = pext32# src mask
