-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD failing-first reproducer (p5): preserved operator probe
-- /private/tmp/claude-501/xunit-r2/p5/src/D.hs (sha256 8a0bee78…).
-- The body below is byte-identical to the probe.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D (I(..), k, sumTo) where
import GHC.Exts
data I = I Int#
sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo n = n +# sumTo (n -# 1#)
{-# NOINLINE sumTo #-}
k :: I
k = I (sumTo 10#)
{-# NOINLINE k #-}
