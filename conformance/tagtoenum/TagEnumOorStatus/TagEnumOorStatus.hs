-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | JVM entry: an uncaught literal out-of-range tag (5# :: Bool). Native
-- folds the literal to the catchable ErrorCall at -O0 and -O1 and exits 1
-- (measured on the pinned oracle); the JVM raises the catchable
-- tagToEnumOutOfRange placeholder, the top handler renders the profile's
-- target_defined.tagtoenum_out_of_range class and message, and the launcher
-- exits 1 (Abi.EXIT_UNCAUGHT). Status-mode differential on the exit code.
module TagEnumOorStatus (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case tagToEnum# 5# :: Bool of
  True -> 1#
  False -> n
