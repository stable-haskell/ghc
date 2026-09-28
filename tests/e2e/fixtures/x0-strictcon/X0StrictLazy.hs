-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | X0 adjacent positive: a lazy-field constructor over untagged
-- parameters needs no seqs; EnforceEpt leaves its application alone.
module X0StrictLazy (entry) where

import GHC.Exts

data Wrap = MkWrap Int# | OtherWrap Int#

data LP = MkLP Wrap Wrap

data Big = MkBig LP LP

useLP :: LP -> Int#
useLP (MkLP x y) = depth x +# depth y
  where
    depth (MkWrap a) = a
    depth (OtherWrap b) = b

go :: Wrap -> Wrap -> Big
go x y = let p = MkLP x y in MkBig p p

entry :: Int# -> Int#
entry n = case go (MkWrap n) (OtherWrap n) of
  MkBig p1 p2 -> useLP p1 +# useLP p2
