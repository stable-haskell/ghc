-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | The stale version: `scale` took a Word#. Only the mutation reads this file.
module N10StaleDocumentLib (scale) where

import GHC.Exts

scale :: Word# -> Word#
scale k = plusWord# (timesWord# k 7##) 1##
{-# NOINLINE scale #-}
