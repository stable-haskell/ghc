-- SPDX-License-Identifier: Apache-2.0
-- Review 1215 finding A1: an admitted function calls a refused function of the
-- same module. The call is reachable, so the link must be refused, naming the
-- foreign operation. The compiler must not crash.
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnliftedFFITypes #-}

module R1Refused (entry) where

import GHC.Exts

foreign import ccall unsafe "labs" c_labs :: Int# -> Int#

helper :: Int# -> Int#
helper k = c_labs k
{-# NOINLINE helper #-}

entry :: Int# -> Int#
entry n = helper n
