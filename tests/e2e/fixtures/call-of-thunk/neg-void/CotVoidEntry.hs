-- SPDX-License-Identifier: Apache-2.0
-- CALL-OF-THUNK void fixture entry: entry n = 43 + n.
-- The JVM backend lowers the StgApp getV [realWorld#] via Apply.applyVoid.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module CotVoidEntry (entry) where
import GHC.Exts
import CotVoidLib (getV)
entry :: Int# -> Int#
entry n = getV realWorld# +# n
