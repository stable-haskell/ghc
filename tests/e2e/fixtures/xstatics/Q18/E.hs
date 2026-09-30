-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
-- XF-1 Q18: E's half of the genuine cross-module constructor cycle.
-- ys reaches back into D.xs; entry observes the head, so both members
-- are reachable statics. Native builds and runs this (7); the JVM
-- refuses it at link (SCC-D3, target-defined until Goal 0006).
module E (C(..), ys, entry) where
import GHC.Exts
import D
data C = C Int# C | N
ys :: C
ys = C 2# xs
{-# NOINLINE ys #-}
entry :: Int# -> Int#
entry n = case ys of { C x _ -> x +# n ; N -> 0# }
