-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY state-fwd fixture entry: fwd is NOINLINE so the forwarder
-- survives; unarisation globalises the local State# formal, so the THUNK call
-- is StgApp getV [void#] (the +# 1# blocks eta-reduction to a bare alias).
-- entry n = 44 + n.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module FwdEntry (entry) where
import GHC.Exts
import FwdLib (getV)
fwd :: State# RealWorld -> Int#
fwd s = getV s +# 1#
{-# NOINLINE fwd #-}
entry :: Int# -> Int#
entry n = fwd realWorld# +# n
