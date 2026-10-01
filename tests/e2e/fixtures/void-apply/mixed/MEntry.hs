-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY mixed negative fixture entry: entry n = 44 + n (native).
-- The JVM backend refuses the StgApp getM [token, box] (mixed void+ref).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module MEntry (entry) where
import GHC.Exts
import MLib (getM)
entry :: Int# -> Int#
entry n = getM realWorld# (I# n)
