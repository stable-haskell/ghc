-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P06Bool (entry) where

import GHC.Exts

isBig :: Int# -> Bool
isBig k = case k ># 100# of
  1# -> True
  _ -> False
{-# OPAQUE isBig #-}

bit :: Int# -> Int#
bit k = case isBig k of
  True -> 1#
  False -> 0#

entry :: Int# -> Int#
entry n = bit n +# 2# *# bit (n -# 100#) +# 4# *# bit (n +# 100#)
