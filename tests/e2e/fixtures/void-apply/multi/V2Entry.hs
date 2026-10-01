-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY multi negative fixture entry: entry n = 44 + n (native).
-- The JVM backend refuses the StgApp getV2 [token, token] (multi-void).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module V2Entry (entry) where
import GHC.Exts
import V2Lib (getV2)
entry :: Int# -> Int#
entry n = getV2 realWorld# realWorld# +# n
