-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module N01LazyField (entry) where

import GHC.Exts

data Box = Box Int#

data Wrap = Wrap Box

mk :: Int# -> Box
mk k = Box (k +# 5#)
{-# NOINLINE mk #-}

wrap :: Int# -> Wrap
wrap k = Wrap (mk k)
{-# NOINLINE wrap #-}

entry :: Int# -> Int#
entry n = case wrap n of Wrap b -> case b of Box x -> x
