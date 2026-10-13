-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module WordQuotRem2Slice (wqr2) where

import GHC.Exts

-- Keep inputs dynamic and preserve the two-result primop in the captured STG.
{-# NOINLINE wqr2 #-}
wqr2 :: Word# -> Word# -> Word# -> (# Word#, Word# #)
wqr2 h l d = quotRemWord2# h l d
