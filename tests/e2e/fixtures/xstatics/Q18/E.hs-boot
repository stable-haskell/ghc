-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
-- XF-1 Q18: the boot side of a genuine cross-module constructor cycle.
-- E.hs-boot declares E's constructor and binding; D.hs is compiled
-- against it, then E.hs against D.
module E where
import GHC.Exts
data C = C Int# C | N
ys :: C
