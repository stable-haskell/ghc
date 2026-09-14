-- SPDX-License-Identifier: Apache-2.0
-- Review 1215 finding A1, positive control: an exported but unreachable
-- function calls a refused function of the same module. The refusal is not
-- reachable from entry, so the program must compile, link and run.
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnliftedFFITypes #-}

module R1Unreached (entry, caller) where

import GHC.Exts

foreign import ccall unsafe "labs" c_labs :: Int# -> Int#

helper :: Int# -> Int#
helper k = c_labs k
{-# NOINLINE helper #-}

caller :: Int# -> Int#
caller k = helper k
{-# NOINLINE caller #-}

entry :: Int# -> Int#
entry n = n +# 1#
