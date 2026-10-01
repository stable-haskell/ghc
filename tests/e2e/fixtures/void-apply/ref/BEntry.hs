-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY ref fixture entry: scrutinise the lifted result of the
-- single-void THUNK call. entry n = 43 + n.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module BEntry (entry) where
import GHC.Exts
import BLib (getB, Box(..))
entry :: Int# -> Int#
entry n = case getB realWorld# of Box r -> r +# n
