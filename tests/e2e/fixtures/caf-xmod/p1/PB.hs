-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD failing-first reproducer (p1): preserved operator probe
-- /private/tmp/claude-501/adr0012-scc/p1/PB.hs (sha256 e55b4498…).
-- The body below is byte-identical to the probe.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module PB (entry) where
import GHC.Exts
import PA
entry :: Int# -> Int#
entry n = case table of
  Box x -> x +# n
