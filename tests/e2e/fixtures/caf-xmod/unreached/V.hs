-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD negative case (unreached): entry never touches U.big. The dead
-- binding references it, so the manifest carries the CAF static while the
-- reachable set excludes it.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module V (entry, dead) where
import GHC.Exts
import U
entry :: Int# -> Int#
entry n = n +# 1#
dead :: Int# -> Int#
dead n = case big of I v -> v +# n
