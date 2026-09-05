-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, DataKinds, KindSignatures #-}
module T3 where
import GHC.Exts
import GHC.TypeLits
import Data.Proxy
f :: (n <= 10) => Proxy n -> Array# [Int] -> Int
f _ _ = 0
