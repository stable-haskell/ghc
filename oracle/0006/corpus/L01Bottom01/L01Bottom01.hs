-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- Reachable bottom CAF, not entered on the success path (freeze §7.1).
module L01Bottom01 (entry) where

import GHC.Exts

data Box = Box Int#

bot :: Box
bot = bot
{-# NOINLINE bot #-}

entry :: Int# -> Int#
entry n =
  case n of
    0# -> case bot of Box x -> x
    _ -> n +# 1#
