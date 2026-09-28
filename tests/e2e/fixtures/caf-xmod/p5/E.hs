-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD failing-first reproducer (p5): preserved operator probe
-- /private/tmp/claude-501/xunit-r2/p5/src/E.hs (sha256 2d974993…).
-- The body below is byte-identical to the probe.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case k of I v -> v +# n
