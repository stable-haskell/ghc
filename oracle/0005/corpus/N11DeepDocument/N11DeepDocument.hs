-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | A valid program; its mutation nests the entry document too deeply to compile.
module N11DeepDocument (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = n *# 3# -# 1#
