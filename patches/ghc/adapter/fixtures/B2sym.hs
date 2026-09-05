-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, DataKinds #-}
module B2 where
import GHC.Exts
import Data.Proxy
f :: Proxy "a = b" -> Array# [Int] -> Int
f _ _ = 0
