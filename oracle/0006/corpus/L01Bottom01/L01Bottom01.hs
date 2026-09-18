-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- Bottom CAF present but not entered (safely observable presence; freeze §7.1).
module L01Bottom01 (entry) where

import GHC.Exts

data Box = Box Int#

bot :: Box
bot = bot
{-# NOINLINE bot #-}

entry :: Int# -> Int#
entry n = n +# 1#
