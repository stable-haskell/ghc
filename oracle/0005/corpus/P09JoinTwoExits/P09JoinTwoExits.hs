-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P09JoinTwoExits (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let go i = case i ># n of
        1# -> i
        _ -> case andI# i 67108863# of
          33333333# -> i *# 2#
          _ -> go (i +# 3#)
   in go 0#
