-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, PolyKinds #-}
module T4 where
import GHC.Exts
import Data.Proxy
f :: Proxy a -> Array# [Int] -> Int
f _ _ = 0
