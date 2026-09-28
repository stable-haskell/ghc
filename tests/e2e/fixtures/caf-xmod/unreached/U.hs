-- SPDX-License-Identifier: Apache-2.0
-- CAF-XMOD negative case (unreached): U owns a CAF no reachable binding
-- uses. The link must leave it unresolved: no registry cell.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module U (I(..), big, sumTo) where
import GHC.Exts
data I = I Int#
sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo n = n +# sumTo (n -# 1#)
{-# NOINLINE sumTo #-}
big :: I
big = I (sumTo 3#)
{-# NOINLINE big #-}
