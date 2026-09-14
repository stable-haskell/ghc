-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S9: a join point reached from a case continuation after a non-tail call.
module S09Join (entry) where

import GHC.Exts

helper :: Int# -> Int#
helper k = remInt# k 5#
{-# NOINLINE helper #-}

entry :: Int# -> Int#
entry n =
  let j :: Int# -> Int#
      j v = v *# 3# +# n
   in case helper n of
        0# -> j 1#
        r -> j (r +# 10#)
