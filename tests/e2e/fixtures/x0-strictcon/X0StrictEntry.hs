-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | X0 preserved reproducer (entry side): strictly consumes the lazy
-- structure that X0StrictLib builds. Compiled separately, so Lib keeps
-- its lazy demand at -O1.
module X0StrictEntry (entry) where

import GHC.Exts
import X0StrictLib

entry :: Int# -> Int#
entry n = case go (MkWrap n) (OtherWrap (n *# 2#)) of
  MkBig p1 p2 -> usePair p1 +# usePair p2
