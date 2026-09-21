-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module ValuePrint (entry) where
import GHC.Exts
entry :: Int# -> Int#
entry n = n +# 1#
