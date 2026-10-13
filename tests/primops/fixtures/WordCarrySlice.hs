-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module WordCarrySlice (addC, subC, wideadd) where

import GHC.Exts

-- Keep inputs dynamic and preserve the two-result primop in the captured STG.
{-# NOINLINE addC #-}
addC :: Word# -> Word# -> (# Word#, Int# #)
addC a b = addWordC# a b

{-# NOINLINE subC #-}
subC :: Word# -> Word# -> (# Word#, Int# #)
subC a b = subWordC# a b

-- plusWord2# returns the HIGH carry first and the LOW sum second.
{-# NOINLINE wideadd #-}
wideadd :: Word# -> Word# -> (# Word#, Word# #)
wideadd a b = plusWord2# a b
