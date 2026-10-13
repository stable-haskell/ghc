-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module WordAdd2Slice (wideadd2) where

import GHC.Exts

-- Focused WordAdd2Op (plusWord2#) slice: the two-word unsigned sum.
-- plusWord2# returns the HIGH carry first and the LOW sum second, the
-- reverse of addWordC#'s (# low, carry #) order. The high lane is a full
-- Word# whose value is exactly 0 or 1.
-- Keep the input dynamic and preserve the two-result primop in STG.
{-# NOINLINE wideadd2 #-}
wideadd2 :: Word# -> Word# -> (# Word#, Word# #)
wideadd2 a b = plusWord2# a b
