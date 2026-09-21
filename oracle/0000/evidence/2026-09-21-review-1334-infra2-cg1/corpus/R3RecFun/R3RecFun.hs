-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module R3RecFun (entry) where
import GHC.Exts

apply1 :: (Int# -> Int#) -> Int# -> Int#
apply1 f x = f x
{-# NOINLINE apply1 #-}

-- Original CG-1 reproducer (docs/research/review-2026-09-21/repro/R3RecFun.hs).
-- Self-recursive single binder; PAP slot is read into its own refs array.
-- Scaled: apply1 go n *# 11# +# 2# with ARGS=3 prints 35 (not 3).
entry :: Int# -> Int#
entry n = let go k = case k of { 0# -> n ; _ -> go (k -# 1#) }
          in apply1 go n *# 11# +# 2#
