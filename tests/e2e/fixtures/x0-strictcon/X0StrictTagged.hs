-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | X0 adjacent positive: a strict constructor over constructor arguments
-- (already tagged) keeps exporting; EnforceEpt leaves its field alone.
module X0StrictTagged (entry) where

import GHC.Exts

data Wrap = MkWrap Int# | OtherWrap Int#

data Pair = MkPair !Wrap !Wrap

usePair :: Pair -> Int#
usePair (MkPair x y) = depth x +# depth y
  where
    depth (MkWrap a) = a
    depth (OtherWrap b) = b

entry :: Int# -> Int#
entry n = usePair p +# usePair p
  where
    p = MkPair (MkWrap n) (OtherWrap n)
