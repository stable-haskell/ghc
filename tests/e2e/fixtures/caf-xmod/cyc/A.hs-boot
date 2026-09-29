-- SPDX-License-Identifier: Apache-2.0
-- CX-3 cyc probe: boot view of A for B's {-# SOURCE #-} import. Only the
-- wired-in Int crosses the boot boundary.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module A (k) where
import GHC.Exts
k :: Int
