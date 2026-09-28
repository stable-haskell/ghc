-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD failing-first reproducer (p1): preserved operator probe
-- /private/tmp/claude-501/adr0012-scc/p1/PA.hs (sha256 fa06c68b…).
-- The body below is byte-identical to the probe.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module PA (Box(..), table) where
import GHC.Exts
data Box = Box Int#
mkBox :: Int# -> Box
mkBox k = Box k
{-# NOINLINE mkBox #-}
table :: Box
table = mkBox 7#
