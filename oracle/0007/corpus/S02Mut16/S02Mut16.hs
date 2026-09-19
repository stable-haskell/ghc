-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module S02Mut16 (entry) where

import GHC.Exts

a :: Int# -> Int#
a 0# = 0#
a k = 1# +# b (k -# 1#)
{-# NOINLINE a #-}

b :: Int# -> Int#
b 0# = 0#
b k = 1# +# a (k -# 1#)
{-# NOINLINE b #-}

entry :: Int# -> Int#
entry n = a n +# 16#
