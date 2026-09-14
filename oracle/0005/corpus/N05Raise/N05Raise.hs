-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | raise# of a real exception: the native run ends uncaught for n > 5. The
-- condition is a case on Int#, since isTrue# is an external call at -O0.
module N05Raise (entry) where

import GHC.Exception (divZeroException)
import GHC.Exts (Int#, raise#, (>#))

entry :: Int# -> Int#
entry n = case n ># 5# of
  1# -> raise# divZeroException
  _ -> n
