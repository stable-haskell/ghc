-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module C1Arrow where
import GHC.Exts
(-->) :: Array# [Int] -> Int -> Int
_ --> n = n
