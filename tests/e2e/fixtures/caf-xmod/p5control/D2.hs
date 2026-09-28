-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD positive control (p5): preserved operator probe
-- /private/tmp/claude-501/xunit-r2/p5/src/D2.hs (sha256 e58d7c92…).
-- Single-module version of p5; links and runs on the base commit.
-- The body below is byte-identical to the probe.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D2 (entry) where
import GHC.Exts
data I = I Int#
sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo n = n +# sumTo (n -# 1#)
{-# NOINLINE sumTo #-}
k :: I
k = I (sumTo 10#)
{-# NOINLINE k #-}
entry :: Int# -> Int#
entry n = case k of I v -> v +# n
