-- SPDX-License-Identifier: Apache-2.0
-- AC13 review finding F1: an entry that returns a boxed Int, not an Int#.
-- The launcher's contract is Int# -> Int#, so the link must refuse it.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module E1Boxed (entry) where

import GHC.Exts

entry :: Int# -> Int
entry n = I# (n +# 1000#)
{-# NOINLINE entry #-}
