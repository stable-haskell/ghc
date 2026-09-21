-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module R3RecFun (entry) where
import GHC.Exts

apply1 :: (Int# -> Int#) -> Int# -> Int#
apply1 f x = f x
{-# NOINLINE apply1 #-}

entry :: Int# -> Int#
entry n = let go k = case k of { 0# -> n ; _ -> go (k -# 1#) }
          in apply1 go n
