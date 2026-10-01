-- SPDX-License-Identifier: Apache-2.0
-- HELLO-VOID-APPLY under negative fixture entry: entry n = 44 + n (native).
-- The void PAP flows through the NOINLINE finish barrier; the JVM backend
-- refuses the local void completion inside finish (S2 scope).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module UEntry (entry) where
import GHC.Exts
import ULib (getU)
finish :: (State# RealWorld -> Int#) -> State# RealWorld -> Int#
finish f s = f s
{-# NOINLINE finish #-}
entry :: Int# -> Int#
entry n = finish (getU realWorld#) realWorld# +# n
