-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
-- | HELLO-STABLENAME AC8: the owner half of the linked cycle. @xs@ is a
-- CAF (never a static constructor: the NOINLINE builder keeps the call
-- visible at -O0 and -O1, so the old linker never sees a cyclic
-- top-level constructor) whose value closes the loop through the CAF
-- cell itself. @ys@ shares the tail. Q14 lineage (X-STATICS-FIX).
module D (C(..), xs, ys, getYs) where
import GHC.Exts
data C = C Int# C | N
{-# NOINLINE mk #-}
mk :: Int# -> C
mk n = C n xs
xs :: C
xs = mk 1#
{-# NOINLINE xs #-}
ys :: C
ys = mk 2#
{-# NOINLINE ys #-}
getYs :: Int# -> C
getYs _ = ys
{-# NOINLINE getYs #-}
