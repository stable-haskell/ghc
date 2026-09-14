-- SPDX-License-Identifier: Apache-2.0
-- Review 1215 finding A2: a non-allocating loop that GHC turns into a
-- recursive join point. It must yield to the dispatcher at least once per fuel
-- interval.
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module R2JoinLoop (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let go i acc = case i ==# n of
        1# -> acc
        _ -> go (i +# 1#) (acc +# remInt# i 7#)
   in go 0# 0#
