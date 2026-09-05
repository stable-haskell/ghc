-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples, ExistentialQuantification, GADTs #-}
module B2 where
import GHC.Exts
data Ex = forall a. Show a => Ex a (Array# [Int])
data G a where
  GA :: Array# [Int] -> G [Int]
mk :: Show a => a -> Array# [Int] -> Ex
mk = Ex
