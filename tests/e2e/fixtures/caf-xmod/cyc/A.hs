-- SPDX-License-Identifier: Apache-2.0
-- CX-3 cyc probe (CAF-XMOD review shape): A owns CAF k = I# (f 4#) and
-- imports B (f, g); B imports {-# SOURCE #-} A (k). The module cycle A->B
-- (import edge) ->A (CAF edge) is refused until X-cycle lands. Native
-- prints 13; Main.hs/ARGS are kept for the X-cycle flip to positive.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module A (k, entry) where
import GHC.Exts
import B (f, g)
k :: Int
k = I# (f 4#)
{-# NOINLINE k #-}
entry :: Int# -> Int#
entry n = g n
