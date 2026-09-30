-- SPDX-License-Identifier: Apache-2.0
-- CALL-OF-THUNK void negative fixture entry: entry n = 43 + n (native).
-- The JVM backend refuses the StgApp getV [realWorld#] (void arity).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module CotVoidEntry (entry) where
import GHC.Exts
import CotVoidLib (getV)
entry :: Int# -> Int#
entry n = getV realWorld# +# n
